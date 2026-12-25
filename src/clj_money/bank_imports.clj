(ns clj-money.bank-imports
  "Works out what importing the transactions read from a bank download (see
  clj-money.bank-files) into an account would do, and builds the
  transactions to post (issue #482).

  The account on the other side of each transaction is the first of:

  1. :rule     - the account of the first of the entity's payee rules
                 (:settings/payee-rules) whose pattern matches the
                 transaction's description. In a pattern, * matches any
                 text and ? any one character, in any case, and the pattern
                 must match the whole description
  2. :history  - the other account of the transaction in the account,
                 over the past year, whose description is most like this
                 one's, comparing the words without digits in them. It
                 must share at least half of them, have just two items and
                 not be pending review
  3. :model    - the account a model suggests (see
                 clj-money.ingestion/TransactionCategorizer)
  4. :fallback - the fallback account, if one is given

  and a transaction none of them places isn't posted. Only a transaction a
  rule placed, or the user (:user, see post), is posted as it is; the
  others are guesses, posted pending the user's review.

  A bank-import entity tracks an import: process plans it in the
  background, saving the plan on it, and post posts it once the user has
  reviewed it.

  A transaction the account already has isn't imported again. An item that
  was imported has the bank's ID for the transaction (OFX FITID) in
  :transaction-item/fit-id, and a transaction with the same ID is already
  there. Otherwise, a transaction is already there when an item in the
  account, without an ID of its own, has the same date and amount and its
  transaction the same description, in any case. Each item there accounts
  for one transaction in the file, so two identical purchases on the same
  day aren't both taken for one."
  (:require [clojure.string :as string]
            [clojure.tools.logging :as log]
            [java-time.api :as t]
            [dgknght.app-lib.core :refer [index-by]]
            [dgknght.app-lib.validation :as v]
            [clj-money.util :as util :refer [id=]]
            [clj-money.entities :as ents]
            [clj-money.accounts :refer [polarize-quantity
                                        derive-action]]
            [clj-money.ingestion :as ing]
            [clj-money.ingestion.statements :as stmts]
            [clj-money.ingestion.text :refer [similarity]]
            [clj-money.ingestion.transactions :as ing-trxs])
  (:import java.util.regex.Pattern))

(defn- glob->pattern
  [glob]
  (Pattern/compile (->> (string/trim glob)
                        (map #(case %
                                \* ".*"
                                \? "."
                                (Pattern/quote (str %))))
                        (apply str))
                   (bit-or Pattern/CASE_INSENSITIVE
                           Pattern/UNICODE_CASE)))

(defn- rule-matcher
  [{:payee-rule/keys [pattern] :as rule}]
  (let [regex (glob->pattern pattern)]
    (fn [description]
      (when (re-matches regex (string/trim (or description "")))
        rule))))

(defn- categorizer
  "Returns a function that returns the first of the rules that matches a
  description, or nil"
  [rules]
  (let [matchers (map rule-matcher rules)]
    (fn [description]
      (some #(% description) matchers))))

(defn- polarize-amount
  "Returns a bank file's amount vis a vis the account, as an item's
  :transaction-item/polarized-quantity is. The amount is positive for money
  into the account, which is a debit to it, whether it's an asset or a
  liability (a payment to a credit card)."
  [amount account]
  (polarize-quantity amount :debit account))

(defn- normalize-description
  [description]
  (some-> description string/trim string/lower-case))

; Banks post card purchases a few days after they're made, so the file may
; give a FITID transaction a different date than the one it was imported on
(def ^:private fit-id-window-days 7)

; How far back to look for an earlier transaction like an imported one
(def ^:private history-days 365)

(defn- existing-items
  "Returns the account's items from a year before the earliest of the
  transactions through a few days after the latest, with their
  transactions' dates and descriptions and their polarized quantities"
  [account transactions]
  (let [dates (sort (map :transaction-date transactions))]
    (->> (ents/select
           {:transaction-item/account (util/->entity-ref account)
            :transaction/transaction-date [:between
                                           (t/minus (first dates)
                                                    (t/days history-days))
                                           (t/plus (last dates)
                                                   (t/days fit-id-window-days))]}
           :entity-type :transaction-item
           ; In Datomic, the reverse ref to the transaction has to come last:
           ; it's pulled rather than found, and the attributes after it would be
           ; paired with the wrong values (issue #486)
           :select-also [:transaction/description
                         :transaction/transaction-date
                         :transaction-item/transaction])
         (map #(assoc %
                      :transaction-item/polarized-quantity
                      (polarize-quantity (:transaction-item/quantity %)
                                         (:transaction-item/action %)
                                         account))))))

(defn- same-transaction?
  [account
   {:keys [transaction-date amount description]}
   {item-date :transaction/transaction-date
    item-description :transaction/description
    :transaction-item/keys [polarized-quantity]}]
  (and (= transaction-date item-date)
       (zero? (compare (polarize-amount amount account)
                       polarized-quantity))
       (= (normalize-description description)
          (normalize-description item-description))))

(defn- fit-id-match?
  [{:keys [fit-id]} item]
  (and fit-id
       (= fit-id (:transaction-item/fit-id item))))

(defn- detail-match?
  "True when the row, and the item, can't be matched by FITID, and they
  have the same date, amount and description. An item with a FITID other
  than the row's is a different transaction at the bank."
  [account {:keys [fit-id] :as row} item]
  (and (or (nil? fit-id)
           (nil? (:transaction-item/fit-id item)))
       (same-transaction? account row item)))

(defn- within-fit-id-window?
  [{:keys [transaction-date]} {item-date :transaction/transaction-date}]
  (<= (abs (t/time-between transaction-date item-date :days))
      fit-id-window-days))

(defn- mark-duplicates
  "Marks each row that matches one of the items as :duplicate, with the
  matched item's transaction. Each item matches one row at most. FITIDs are
  matched first, so that a row matched by its details doesn't take an item
  a later row has the FITID of."
  [rows items account]
  (let [match (fn [[rows used] match?]
                (reduce (fn [[result used] row]
                          (if-let [item (when-not (:status row)
                                          (some #(when (and (not (used (:id %)))
                                                            (match? row %))
                                                   %)
                                                items))]
                            [(conj result (assoc row
                                                 :status :duplicate
                                                 :transaction (util/->entity-ref
                                                                (:transaction-item/transaction item))))
                             (conj used (:id item))]
                            [(conj result row) used]))
                        [[] used]
                        rows))]
    (-> [rows #{}]
        (match #(and (within-fit-id-window? %1 %2)
                     (fit-id-match? %1 %2)))
        (match (partial detail-match? account))
        first)))

(defn- place
  "Puts the row in the account, chosen by the given step"
  [row account categorized-by & {:as more}]
  (merge row
         {:status :new
          :account (util/->entity-ref account)
          :categorized-by categorized-by}
         more))

(def ^:private unplaced? (complement :status))

(defn- apply-rules
  [rows {:keys [entity account account-ids]}]
  (let [categorize (->> (get-in entity [:entity/settings :settings/payee-rules])
                        (filter (fn [{other :payee-rule/account}]
                                  (and (account-ids (:id other))
                                       (not (id= other account)))))
                        categorizer)]
    (mapv (fn [row]
            (if-let [rule (when (unplaced? row)
                            (categorize (:description row)))]
              (place row (:payee-rule/account rule) :rule :rule rule)
              row))
          rows)))

; Store numbers, locations and reference codes vary from one purchase to
; the next, so words with digits in them are left out of the comparison
(defn- comparable-description
  [description]
  (string/replace (or description "") #"\S*\d\S*" " "))

; The share of words (those without digits) that an earlier transaction's
; description must have in common with a row's
(def ^:private min-similarity 0.5)

(defn- similar-items
  "Returns the items whose transactions' descriptions are like the row's,
  most like it first, and the latest first among those alike"
  [{:keys [description]} items]
  (let [description (comparable-description description)]
    (->> items
         (keep (fn [item]
                 (let [s (similarity description
                                     (comparable-description
                                       (:transaction/description item)))]
                   (when (<= min-similarity s)
                     [s item]))))
         (sort-by (fn [[s item]]
                    [(- s)
                     (- (.toEpochDay ^java.time.LocalDate
                                     (:transaction/transaction-date item)))]))
         (map second))))

; The candidates considered for each row, so that a few transactions that
; can't serve (split, or pending review) don't leave it without one
(def ^:private history-candidates 3)

(defn- precedent-account
  "Returns the other account of an earlier transaction that can serve as a
  precedent: one with two items, that the user has reviewed, whose other
  account still exists"
  [{:transaction/keys [items review-status]} {:keys [account account-ids]}]
  (when (and (= 2 (count items))
             (not= :pending review-status))
    (let [other (some #(when-not (id= account (:transaction-item/account %))
                         (:transaction-item/account %))
                      items)]
      (when (and other (account-ids (:id other)))
        other))))

(defn- apply-history
  [rows {:keys [items] :as ctx}]
  (let [candidates (->> rows
                        (filter unplaced?)
                        (map (fn [row]
                               [row (take history-candidates (similar-items row items))]))
                        (into {}))
        trx-ids (->> (vals candidates)
                     (mapcat identity)
                     (map (comp :id :transaction-item/transaction))
                     distinct
                     vec)
        trxs (if (seq trx-ids)
               (index-by :id (ents/select {:id [:in trx-ids]}
                                          :entity-type :transaction))
               {})]
    (mapv (fn [row]
            (if-let [[other trx] (some (fn [item]
                                         (let [trx (trxs (:id (:transaction-item/transaction item)))]
                                           (when-let [other (some-> trx (precedent-account ctx))]
                                             [other trx])))
                                       (candidates row))]
              (place row other :history :precedent (util/->entity-ref trx))
              row))
          rows)))

; The most transactions sent to the model at once, so that its answer fits
; in its output
(def ^:private model-batch-size 100)

(defn- suggestions
  "Returns the model's suggestions for the rows, a map of each row's index
  in the plan to the path of its account, or nil if the model can't be
  asked"
  [indexed-rows categorizer {:keys [entity account]}]
  (try
    (->> indexed-rows
         (map (fn [[index row]]
                (assoc (select-keys row [:transaction-date :description :amount])
                       :index index)))
         (partition-all model-batch-size)
         (mapcat #(:transactions
                    (ing/categorize-transactions categorizer
                                                 (vec %)
                                                 entity
                                                 {:account-options (ing-trxs/account-options entity account)})))
         (keep (fn [{:keys [index category]}]
                 (when (and (integer? index) category)
                   [index category])))
         (into {}))
    (catch Exception e
      (log/warn e "Unable to get the model's suggestions for the imported transactions")
      nil)))

(defn- apply-model
  [rows categorizer {:keys [entity account] :as ctx}]
  (let [unplaced (keep-indexed (fn [i row]
                                 (when (unplaced? row) [i row]))
                               rows)]
    (if-let [suggested (when (and categorizer (seq unplaced))
                         (suggestions unplaced categorizer ctx))]
      (let [by-path (stmts/accounts-by-path entity)]
        (vec (map-indexed (fn [i row]
                            (let [other (some-> (suggested i) by-path)]
                              (if (and (unplaced? row)
                                       other
                                       (not (id= other account)))
                                (place row other :model)
                                row)))
                          rows)))
      rows)))

(defn- apply-fallback
  [rows fallback-account]
  (mapv #(if (unplaced? %)
           (if fallback-account
             (place % fallback-account :fallback)
             (assoc % :status :uncategorized))
           %)
        rows))

(defn plan
  "Returns what importing the transactions read from a bank download into
  the account would do: each transaction with a :status of

    :new           - it will be posted, with the account on the other side
                     in :account, and the step that chose it (see the
                     namespace docstring) in :categorized-by: :rule, with
                     the payee rule in :rule, :history, with the earlier
                     transaction in :precedent, :model or :fallback
    :duplicate     - the account already has it, in :transaction
    :uncategorized - nothing placed it, so it won't be posted

  Transactions with no amount are left out, as there's nothing to post.

  Options:
    :categorizer      - the clj-money.ingestion/TransactionCategorizer to
                        ask for the transactions neither a rule nor an
                        earlier transaction placed. When it's missing, or
                        it fails, the step is skipped
    :fallback-account - the account for the transactions nothing else
                        placed"
  [account transactions & {:keys [categorizer fallback-account]}]
  (let [rows (vec (remove (comp zero? :amount) transactions))]
    (if (empty? rows)
      []
      (let [entity (ents/find (:account/entity account))
            items (existing-items account rows)
            ctx {:entity entity
                 :account account
                 :items items
                 :account-ids (->> (ents/select {:account/entity (util/->entity-ref entity)})
                                   (map :id)
                                   set)}]
        (-> rows
            (mark-duplicates items account)
            (apply-rules ctx)
            (apply-history ctx)
            (apply-model categorizer ctx)
            (apply-fallback fallback-account))))))

(defn make-trx
  "Returns the transaction to post for a :new row of the plan. Money into
  the account is a debit to it, and money out a credit, for an asset account
  and a liability alike. Unless a payee rule or the user chose the other
  account, the transaction is pending the user's review."
  [{:keys [transaction-date description amount fit-id categorized-by]
    other :account}
   account]
  (let [quantity (abs amount)
        action (derive-action (polarize-amount amount account) account)
        other-action (if (= :debit action) :credit :debit)]
    (cond-> #:transaction{:entity (:account/entity account)
                          :source :bank-import
                          :transaction-date transaction-date
                          :description description
                          :items [(cond-> #:transaction-item{:account (util/->entity-ref account)
                                                             :action action
                                                             :quantity quantity}
                                    fit-id (assoc :transaction-item/fit-id fit-id))
                                  #:transaction-item{:account (util/->entity-ref other)
                                                     :action other-action
                                                     :quantity quantity}]}
      (not (#{:rule :user} categorized-by)) (assoc :transaction/review-status :pending))))

(defn- error-message
  [e default]
  (if-let [errors (some->> (::v/errors (ex-data e))
                           (tree-seq coll? seq)
                           (filter string?)
                           distinct
                           seq)]
    (string/join " " errors)
    (or (ex-message e) default)))

(defn process
  "Plans the import of the transactions into the bank import's account (see
  plan, which takes the same options), and saves the plan on it, ready to
  post. Returns the bank import, :ready, or :failed with the error."
  [bank-import transactions & {:as opts}]
  (let [bank-import (ents/put (assoc bank-import :bank-import/status :processing))]
    (try
      (ents/put (assoc bank-import
                       :bank-import/status :ready
                       :bank-import/plan (plan (ents/find (:bank-import/account bank-import))
                                               transactions
                                               opts)))
      (catch Exception e
        (log/error e "Unable to plan the bank import")
        (ents/put (assoc bank-import
                         :bank-import/status :failed
                         :bank-import/error (error-message e "The import could not be planned.")))))))

(defn- invalid
  [msg data]
  (ex-info msg (assoc data ::error ::invalid)))

(defn- apply-change
  [plan {:keys [index account skip?] :as change}]
  (let [{:keys [status]} (get plan index)]
    (cond
      (not (and (integer? index) (< -1 index (count plan))))
      (throw (invalid "There's no transaction with that index in the import." {:change change}))

      (and skip? (= :new status))
      (assoc-in plan [index :status] :skipped)

      (and account (#{:new :uncategorized} status))
      (update-in plan [index] #(-> %
                                   (dissoc :rule :precedent)
                                   (assoc :status :new
                                          :account (util/->entity-ref account)
                                          :categorized-by :user)))

      :else
      (throw (invalid "Only a new or uncategorized transaction can be given an account, and only a new one skipped."
                      {:change change})))))

(defn- postable?
  [{:bank-import/keys [status plan]}]
  (or (= :ready status)
      ; a post that stopped part of the way through can be finished
      (and (= :failed status) (seq plan))))

(defn post
  "Posts the transactions of the bank import's plan that are :new, after
  applying the user's changes, each one of

    {:index 3 :account {:id 12}} - posts the transaction (new or
                                   uncategorized) to the account, as it is
    {:index 4 :skip? true}       - leaves the new transaction out

  where :index is the transaction's position in the plan. The account must
  belong to the entity (the caller checks it). Each posted transaction is
  marked :posted, with its :transaction. Returns the bank import, :posted,
  or, if a transaction can't be saved, :failed with the error, keeping
  those already posted, so that posting again posts the rest.

  Throws an ex-info with ::error ::invalid when the import isn't ready to
  post or a change can't be applied."
  [{:bank-import/keys [account] :as bank-import} & {:keys [changes]}]
  (when-not (postable? bank-import)
    (throw (invalid "The import isn't ready to post." {:status (:bank-import/status bank-import)})))
  (let [account (ents/find account)
        plan (reduce apply-change (:bank-import/plan bank-import) changes)
        posted (atom plan)]
    (try
      (doseq [[index row] (map-indexed vector plan)
              :when (= :new (:status row))]
        (let [trx (ents/put (make-trx row account))]
          (swap! posted update-in [index] assoc
                 :status :posted
                 :transaction (util/->entity-ref trx))))
      (ents/put (assoc bank-import
                       :bank-import/status :posted
                       :bank-import/plan @posted
                       :bank-import/error nil))
      (catch Exception e
        (log/error e "Unable to post the bank import")
        (ents/put (assoc bank-import
                         :bank-import/status :failed
                         :bank-import/plan @posted
                         :bank-import/error (error-message e "The import could not be posted.")))))))
