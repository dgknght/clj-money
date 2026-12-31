(ns clj-money.entities.transactions
  (:require [clojure.spec.alpha :as s]
            [clojure.core.async :as a]
            [clojure.string :as string]
            [clojure.tools.logging :as log]
            [clojure.pprint :refer [pprint]]
            [clojure.walk :refer [postwalk]]
            [java-time.api :as t]
            [dgknght.app-lib.core :refer [index-by
                                          update-in-if
                                          presence]]
            [dgknght.app-lib.validation :as v]
            [clj-money.db :as db]
            [clj-money.util :as util :refer [id=]]
            [clj-money.dates :as dates]
            [clj-money.transactions :as trxs]
            [clj-money.entities :as entities]
            [clj-money.entities.accounts :as accts]
            [clj-money.entities.lots :as lots]
            [clj-money.entities.propagation :as prop]
            [clj-money.accounts :as acts]))

(defn- unbox
  "Takes either an entity or a tuple containing and entity
  in the second position and returns the entity."
  [x]
  (if (vector? x) (second x) x))

(defn- new-transaction-has-items?
  [input]
  (if (vector? input)
    (if (= :simple (first input))
      true
      (new-transaction-has-items? (second input)))
    (or (:id input)
        (seq (:transaction/items input)))))

(v/reg-spec new-transaction-has-items?
            {:message "A new transaction must have items"
             :path [:transaction/items]})

(defn- no-items-use-parent-only-account?
  [{:transaction/keys [items]}]
  (->> (or items [])
       (map #(if (vector? %) (second %) %))
       (map :transaction-item/account)
       (not-any? #(-> % :account/system-tags :parent-only))))

(v/reg-spec no-items-use-parent-only-account?
            {:message "A parent-only account cannot receive transaction items"
             :path [:transaction/items]})

(defn- review-status-matches-source?
  "An ingested transaction always has a review status. One imported from a
  bank download has one only when no payee rule categorized it. Nothing else
  can be pending review."
  [input]
  (let [{:transaction/keys [source review-status]} (unbox input)]
    (case source
      :ingestion (some? review-status)
      :bank-import true
      (not= :pending review-status))))

(v/reg-spec review-status-matches-source?
            {:message "An ingested transaction must have a review status, and only an ingested or imported transaction can be pending review"
             :path [:transaction/review-status]})

(defn- qty-comparable
  [item]
  (-> item
      unbox
      (select-keys [:id
                    :transaction-item/quantity
                    :transaction-item/action])))

(declare reconciled-items-for-trx)

(defn- items-after
  "Returns the submitted items of an existing transaction, indexed by id, or
  nil if the transaction is new or its items weren't submitted."
  [{:transaction/keys [items] :as trx}]
  (when (and (:id trx) items)
    (->> items
         (map unbox)
         (index-by :id))))

(defn- no-reconciled-quantities-changed*
  [trx]
  (if-let [after (items-after trx)]
    (->> (reconciled-items-for-trx trx)
         (map qty-comparable)
         (remove #(= % (qty-comparable (after (:id %)))))
         empty?)
    true))

(def ^:private no-reconciled-quantities-changed?
  (comp no-reconciled-quantities-changed*
        unbox))

(v/reg-spec no-reconciled-quantities-changed? {:message "A reconciled quantity cannot be updated"
                                               :path [:transaction/items]})

(defn- reconciled-account-family
  "Returns the ids of the reconciled account and all of its descendants"
  [{:reconciliation/keys [account]}]
  (->> (entities/select (util/->entity-ref account)
                        :entity-type :account
                        :include-children? true)
       (map :id)
       set))

(defn- stays-in-reconciled-account?
  "True if the item's account after the update is the account that was
  reconciled or one of its descendants. A reconciliation's account only has
  items from its children when it was reconciled with \"include children\",
  so an item can move from a child to a sibling or to its parent only in that
  case. The include-children option isn't saved with the reconciliation, so
  an item in the reconciled account itself can always move down to one of its
  children."
  [after]
  (fn [{:keys [id] :transaction-item/keys [account reconciliation]}]
    (let [new-account (some-> (after id) :transaction-item/account :id)]
      (or (nil? new-account)
          (id= account new-account)
          (contains? (reconciled-account-family reconciliation)
                     new-account)))))

(defn- reconciled-items-stay-in-reconciled-account*
  [trx]
  (if-let [after (items-after trx)]
    (every? (stays-in-reconciled-account? after)
            (reconciled-items-for-trx trx))
    true))

(def ^:private reconciled-items-stay-in-reconciled-account?
  (comp reconciled-items-stay-in-reconciled-account*
        unbox))

(v/reg-spec reconciled-items-stay-in-reconciled-account?
            {:message "A reconciled item can only move within the reconciled account and its children"
             :path [:transaction/items]})

(v/reg-msg trxs/sum-of-credits-equals-sum-of-debits? "Sum of debits must equal the sum of credits")

(def actions
  "Set of valid transaction action values, includes :debit and :credit"
  #{:debit :credit})

(s/def :lot-item/lot ::entities/entity-ref)
(s/def :lot-item/action #{:buy :sell :transfer :receive})
(s/def :lot-item/shares decimal?)
(s/def ::entities/lot-item (s/keys :req [:lot-item/lot
                                         :lot-item/shares
                                         :lot-item/action
                                         :lot-item/price]))
(s/def :transaction/lot-items (s/coll-of ::entities/lot-item))

(s/def ::entities/transaction (s/and (s/merge ::trxs/common-transaction
                                              (s/keys :opt [:transaction/items
                                                            :transaction/lot-items]))
                                     trxs/sum-of-credits-equals-sum-of-debits?
                                     no-reconciled-quantities-changed?
                                     reconciled-items-stay-in-reconciled-account?
                                     new-transaction-has-items?
                                     no-items-use-parent-only-account?
                                     review-status-matches-source?))

(defn- specified-entry?
  [ks]
  (every-pred map-entry?
              (comp ks key)))

(defn- empty-strings->nils
  [entity & keys]
  (let [specified? (specified-entry? (set keys))]
    (postwalk (fn [x]
                (if (specified? x)
                  (update-in x [1] presence)
                  x))
              entity)))

(defn- fetch-accounts
  "Given a list of item account maps or account references,
  return a map of the references accounts indexed by :id."
  [entities-or-refs]
  (some->> entities-or-refs
           (filter #(= #{:id} (set (keys %))))
           (map :id)
           seq
           vec
           entities/find-many
           (index-by :id)))

(defn- lookup-accounts-simple
  [{:as trx :transaction/keys [credit-account debit-account]}]
  (if-let [accounts (fetch-accounts [credit-account
                                     debit-account])]
    (-> trx
        (update-in [:transaction/debit-account] #(accounts (:id %) %))
        (update-in [:transaction/credit-account] #(accounts (:id %) %))) 
    trx))

(defn- lookup-accounts-bilateral
  [{:as trx :transaction/keys [items]}]
  (if-let [accounts (some->> items
                             (mapcat trxs/account-items)
                             (map :account-item/account)
                             fetch-accounts)]
    (update-in trx [:transaction/items]
               (fn [items]
                 (map (fn [item]
                        (-> item
                            (update-in [:transaction-item/debit-item
                                        :account-item/account]
                                       #(accounts (:id %) %))
                            (update-in [:transaction-item/credit-item
                                        :account-item/account]
                                       #(accounts (:id %) %))))
                      items)))
    trx))

(defn- lookup-accounts-unilateral
  [trx]
  (update-in trx
             [:transaction/items]
             (fn [items]
               (if-let [accounts (some->> items
                                          (map :transaction-item/account)
                                          fetch-accounts)]
                 (map (fn [item]
                        (update-in item
                                   [:transaction-item/account]
                                   #(accounts (:id %) %)))
                      items)
                 items))))

(defn- lookup-accounts
  [input]
  (let [res (s/conform ::trxs/transaction input)]
    (if (= ::s/invalid res)
      input
      (case (first res)
        :simple (lookup-accounts-simple input)
        :bilateral (lookup-accounts-bilateral input)
        :unilateral (lookup-accounts-unilateral input)))))

(defn- strip-redundant-values
  [trx]
  (update-in trx
             [:transaction/items]
             (fn [items]
               (map (fn [{:transaction-item/keys [value quantity] :as item}]
                      (if (= value quantity)
                        (dissoc item :transaction-item/value)
                        item))
                    items))))

(defn normalize
  "Convert the transaction from the given format to unilateral
  and infer missing values where possible"
  [trx]
  ; ->unilateral returns nil if it can't identify the submitted
  ; format in order to convert. In this case, just continue on
  ; and let validation identify the problem
  (or (some-> trx
              lookup-accounts
              trxs/->unilateral
              strip-redundant-values)
      trx))

(defmethod entities/before-validation :transaction
  [trx]
  (-> trx
      empty-strings->nils
      normalize))

(defmethod entities/before-save :transaction
  [{:transaction/keys [items] :as trx}]
  ; TODO: store this in meta data instead
  (cond-> trx
    (seq items)
    (assoc :transaction/value (->> items
                                   (filter #(= :credit (:transaction-item/action %)))
                                   (map :transaction-item/quantity)
                                   (reduce + 0M)))))

(defn items-by-account
  "Returns the transaction items for the specified account"
  [account & {:as options}]
  ; :transaction-item/index is assigned per-account in strict transaction-date
  ; order, so it's sufficient on its own to sort items most-recent-first --
  ; :select-also is still needed, though, since callers use the date itself.
  (entities/select (acts/->criteria account options)
                   :sort [[:transaction-item/index :desc]]
                   :select-also [:transaction/transaction-date]))

(def ^:dynamic *search-result-limit* 100)
(def ^:dynamic *item-scan-limit* 500)
(def ^:dynamic *description-scan-limit* 500)

(defn- matches-description?
  [description]
  (let [needle (string/lower-case description)]
    (fn [trx]
      (string/includes? (string/lower-case (:transaction/description trx))
                        needle))))

(defn- find-description
  "Locates a :transaction/description value in criteria that may be a plain
  map or a stowaway conjunction, e.g. [:and {...} {...}]."
  [criteria]
  (cond
    (map? criteria) (:transaction/description criteria)
    (vector? criteria) (some find-description (rest criteria))))

(defn- strip-description
  "Removes :transaction/description from criteria that may be a plain map or
  a stowaway conjunction, preserving the overall shape."
  [criteria]
  (cond
    (map? criteria) (dissoc criteria :transaction/description)
    (vector? criteria) (into [(first criteria)] (map strip-description (rest criteria)))
    :else criteria))

(defn- has-item-criteria?
  "True if criteria (a plain map or a stowaway conjunction) constrains
  :transaction-item/* attributes, meaning the search must be scoped through
  transaction items rather than queried directly against transactions."
  [criteria]
  (cond
    (map? criteria) (boolean (some criteria [:transaction-item/quantity
                                             :transaction-item/account]))
    (vector? criteria) (boolean (some has-item-criteria? (rest criteria)))))

(def ^:private item-attrs
  [:transaction-item/quantity :transaction-item/account])

(defn- item-criteria
  "Extracts just the :transaction-item/* portion of criteria (a plain map or
  a stowaway conjunction), for querying transaction items independently of
  the :transaction/* (entity, transaction-date) scope."
  [criteria]
  (cond
    (map? criteria) (select-keys criteria item-attrs)
    (vector? criteria) (apply merge (map item-criteria (rest criteria)))))

(defn- strip-item-criteria
  "Removes the :transaction-item/* portion of criteria (a plain map or a
  stowaway conjunction), preserving the overall shape, so that the
  remaining :transaction/* (and :entity/* scope) criteria can be queried
  without joining through transaction items."
  [criteria]
  (cond
    (map? criteria) (apply dissoc criteria item-attrs)
    (vector? criteria) (into [(first criteria)] (map strip-item-criteria (rest criteria)))
    :else criteria))

(defn- date-scoped-transactions
  "Finds transactions matching only the :transaction/* (and :entity/*
  scope) portion of criteria. Sorts by transaction date, most recent
  first, and caps at default-limit, unless overridden via options
  (:sort, :limit -- an explicit :limit nil means no limit at all);
  other entities/select options (:include-items?, :select-also, etc.)
  are passed through as-is."
  [criteria default-limit options]
  (entities/select (strip-item-criteria criteria)
                   (merge {:sort [[:transaction/transaction-date :desc]]
                           :limit default-limit}
                          options
                          {:entity-type :transaction})))

(defn- search-by-item
  "Finds transactions matching both :transaction/* criteria (entity,
  transaction-date, etc.) and :transaction-item/* criteria (quantity,
  account). The date-bounded candidate transactions and the item-matching
  transactions are resolved with two independent, narrowly-scoped queries
  and intersected in memory, rather than joining :transaction-item through
  :transaction to :entity in a single query: across an entity with a large
  transaction history, that join has been observed to exhaust heap
  evaluating the item-side match before the date/entity criteria ever get a
  chance to narrow things down.

  The item-matching query is intentionally unbounded: transaction items
  don't carry their own transaction-date, so there's no way to sort them
  by date to keep only the most recent *item-scan-limit* -- an arbitrary
  (e.g. insertion-order) subset would rarely overlap with the date-bounded
  candidates, and *item-scan-limit* is only meant to bound the join, not
  the (cheap, unjoined) attribute scan itself. *item-scan-limit* still
  bounds the date-scoped side, so it's the oldest date-bounded candidates
  that get dropped, not an arbitrary subset.

  options may include :include-items?/:select-also (passed through to the
  date-scoped query); :limit is intentionally NOT honored here -- search
  applies the final result limit itself, after any description filtering,
  since truncating before that filter runs risks dropping matches (see
  search's docstring)."
  [criteria options]
  (let [trxs (date-scoped-transactions criteria *item-scan-limit* (dissoc options :limit))
        matching-trx-ids (->> (entities/select (item-criteria criteria)
                                               :entity-type :transaction-item
                                               :select-also [:transaction-item/transaction])
                              (map (comp :id :transaction-item/transaction))
                              set)]
    (filter (comp matching-trx-ids :id) trxs)))

(defn- search-by-transaction
  "Finds transactions directly, for criteria with no :transaction-item/*
  constraints, avoiding an unnecessary (and lossy, once *item-scan-limit* is
  reached) join through transaction items. scan-limit bounds how many
  date-sorted candidates come back; see search's docstring for why this is
  a separate concern from options' :limit. Other options (:include-items?,
  :select-also, etc.) are passed through as-is."
  [criteria scan-limit options]
  (date-scoped-transactions criteria scan-limit (dissoc options :limit)))

(defn search
  "Returns transactions matching the given criteria, which may combine
  :transaction/* attributes (entity, transaction-date, etc.) with
  :transaction-item/* attributes (quantity, account) that must match on the
  same item. :transaction/description, if present, is matched as a
  case-insensitive partial match, applied after the underlying query since
  partial-text matching isn't uniformly supported by the storage backends.

  Because that description match happens in Clojure, the underlying scan
  can't be capped at the final result count first -- a match beyond that
  cap would be silently dropped before the description filter ever saw
  it. So when a description filter is present, the scan is instead capped
  at the more generous *description-scan-limit*, filtered, and only then
  is the real limit applied; without a description filter, the real limit
  can be (and is) pushed straight down to the underlying query as before.

  options are the same ones entities/select accepts (:include-items?,
  :select-also, etc.), plus :limit, which (unlike elsewhere) may be
  explicitly nil to mean no limit at all rather than the search default
  (*search-result-limit*)."
  ([criteria] (search criteria {}))
  ([criteria options]
   (let [description (find-description criteria)
         db-criteria (strip-description criteria)
         final-limit (get options :limit *search-result-limit*)
         trxs (if (has-item-criteria? db-criteria)
                (search-by-item db-criteria options)
                (search-by-transaction db-criteria
                                       (if description *description-scan-limit* final-limit)
                                       options))]
     (cond->> trxs
       description (filter (matches-description? description))
       final-limit (take final-limit)))))

(defn- last-transaction-item-before
  "Returns the last indexed item in the account before the date. Items that
  haven't been indexed yet (i.e., whose transactions have been saved, but not
  yet propagated) are skipped, as they can't serve as a basis; propagating
  them re-indexes the items that follow them."
  [account date]
  (entities/find-by
    {:transaction-item/account account
     :transaction-item/index [:!= nil]
     :transaction/transaction-date [:< date]}
    :entity-type :transaction-item
    :sort [[:transaction-item/index :desc]]))

(defn last-transaction-item-on-or-before
  [{:as account :account/keys [transaction-date-range]} date]
  (when transaction-date-range
    (entities/find-by {:transaction-item/account account
                       :transaction/transaction-date [:between
                                                      (first transaction-date-range)
                                                      date]}
                      :entity-type :transaction-item
                      ; :transaction-item/index is assigned per-account by
                      ; re-index in strict transaction-date order, so it
                      ; already reflects date order on its own -- no need to
                      ; sort by (and therefore join to) :transaction/transaction-date
                      ; as well. See #56: doing so previously required
                      ; :select-also, and a missing/stray value there could
                      ; make an older item outrank a truly more recent one.
                      :sort [[:transaction-item/index :desc]])))

(defn balance-delta
  "Returns the change in balance during the specified period for the specified account"
  [account start end]
  (let [t1 (last-transaction-item-before account start)
        t2 (last-transaction-item-on-or-before account end)]
    (- (:transaction-item/balance t2 0M)
       (:transaction-item/balance t1 0M))))

(defn balance-as-of
  "Returns the balance for the specified account as of the specified date"
  ([account year month day]
   (balance-as-of account (t/local-date year month day)))
  ([account as-of]
   (or (:transaction-item/balance
         (last-transaction-item-on-or-before account as-of))
       0M)))

(defn- apply-prev
  "Given a transaction item and the previous transaction item,
  update the index and balance attributes of the item."
  [{:as item :transaction-item/keys [quantity action account]}
   {prev-index :transaction-item/index
    prev-balance :transaction-item/balance
    :as prev-item}]
  {:pre [(:transaction-item/balance prev-item)
         (:transaction-item/index prev-item)]}
  (assoc item
         :transaction-item/index (inc prev-index)
         :transaction-item/balance (+ (acts/polarize-quantity quantity action account)
                                      prev-balance)))

(def ^:private initial-basis
  #:transaction-item{:index -1
                 :balance 0M})

(defn- propagation-basis
  "Given and account and a date, return the last item before
  the date. If no such item exists, return a dummy item with
  starting index and balance values."
  [account date]
  (or (when (util/live-id? account)
        (last-transaction-item-before account date))
      initial-basis))

(defn- default-commodity?
  "True when the account's commodity is the entity's reporting/base commodity,
  which never needs a price lookup. Prefers the entity's explicitly configured
  default commodity, but falls back to its currency-type commodity, since most
  entities never have :settings/default-commodity set explicitly."
  [{:account/keys [commodity]
    {{:settings/keys [default-commodity]} :entity/settings :as entity} :account/entity}]
  (id= commodity (or default-commodity
                     (accts/default-commodity entity))))

(defn- fetch-latest-price
  [{:commodity/keys [price-date-range] :as commodity}]
  (when price-date-range
    (:price/value
      (entities/find-by
        {:price/commodity commodity
         :price/trade-date (apply vector :between price-date-range)}
        :sort [[:price/trade-date :desc]]))))

(defn- re-index
  "Given an account and a list of account items, take the index and balance
  of the 1st item and calculate indices and balances forward, then
  apply the final to the account. Returns a sequence of all updated
  entities, which may be fewer than the input.

  Additionally, an attempt is made to calculate the ending value of the account
  based on the most recent price of the tracked commodity. This price may be
  supplied in the account at :account/commodity-price, or it will be searched
  and will default to 1M if not found."
  ([account basis items]
   (re-index account basis {} items))
  ([{:as account :account/keys [commodity]}
    basis
    {:keys [force?]}
    items]
   {:pre [account (every? :transaction/transaction-date items)]}
   (if (empty? items)
     [(cond-> (assoc account
                     :account/quantity (:transaction-item/balance basis 0M)
                     :account/value (:transaction-item/value basis 0M))
        (= -1 (:transaction-item/index basis))
        (assoc :account/transaction-date-range nil))]
     (let [updated-items (->> items
                              (reduce (fn [output item]
                                        (let [updated (apply-prev item (last output))]
                                          (if (and (= item updated)
                                                   (not force?))
                                            (reduced output)
                                            (conj output updated))))
                                      [basis])
                              (drop 1)
                              (map #(dissoc % :transaction/transaction-date)))
           final-qty (or (:transaction-item/balance (last updated-items))
                         (:transaction-item/balance basis))
           price (or (when (default-commodity? account) 1M)
                     (:account/commodity-price account)
                     (fetch-latest-price commodity)
                     (throw (ex-info "No price found for commodity" {:commodity commodity})))]
       (if (= (count updated-items)
              (count items))
         (cons (-> account
                   (dates/push-entity-boundary :account/transaction-date-range
                                               (:transaction/transaction-date (last items))
                                               (some :transaction/transaction-date
                                                     (cons basis
                                                           items)))
                   (assoc :account/quantity final-qty
                          :account/value (* final-qty price)))
               updated-items)
         updated-items)))))

(defn- transaction-items-on-or-after
  [account as-of]
  (entities/select {:transaction-item/account account
                    :transaction/transaction-date [:>= as-of]}
                   :entity-type :transaction-item
                   :sort [:transaction/transaction-date
                          :transaction-item/index]
                   :select-also [:transaction/transaction-date]))

(defn- propagate-transaction-items
  "Returns a function that takes a list of transaction items and returns the
  items along with any other items affected by the transaction, and the updated
  account, if the account is also updated"
  [& {:keys [as-of delete? force?]}]
  (fn [[_ [{:transaction-item/keys [account]} :as items]]]
    {:pre [account]}
    (let [ids (->> items
                   (map :id)
                   set)
          affected-items (if (util/temp-id? account)
                           []
                           (->> (transaction-items-on-or-after account as-of)
                                (remove (comp ids :id))
                                (map #(assoc % :transaction-item/account account))))]
      (re-index (if delete?
                  account
                  (dates/push-entity-boundary
                    account
                    :account/transaction-date-range
                    as-of))
                (propagation-basis account as-of)
                {:force? force?}
                (sort-by :transaction/transaction-date t/before?
                         (cond->> affected-items
                           (not delete?) (concat items)))))))

(defn- realize-commodities
  "Given a list of accounts, looks up the commodities"
  [accounts]
  (when (seq accounts)
    (let [commodities (->> accounts
                           (map (comp :id :account/commodity))
                           set
                           seq
                           entities/find-many
                           (index-by :id))]
      (map #(update-in %
                       [:account/commodity]
                       (comp commodities :id))
           accounts))))

(defn- account-ref-ids
  "Extracts and returns the account ids from references from the account
  items, omitting any complete account entities."
  [items]
  (->> items
       (map :transaction-item/account)
       (filter util/entity-ref?)
       (map :id)
       set
       seq))

; TODO: Need to think some more about how to handle differences
; between the account in the item (when not a simple entity-ref) and
; the account read from the database.
; It's possible the caller has made unsaved changes they want to keep.
; It's also possble the account has changed since the specified account
; was read from the database.
(defn- realize-accounts
  "Given a list of account items, replace any account references with full
  account maps."
  ([entity]
   (partial realize-accounts entity))
  ([entity items]
   (if-let [account-ids (account-ref-ids items)]
     (let [accounts (->> (entities/find-many account-ids)
                         (map #(assoc % :account/entity entity))
                         realize-commodities
                         (index-by :id))]
       (map #(update-in %
                        [:transaction-item/account]
                        (comp accounts :id))
            items))
     items)))

(def ^:private transaction-item?
  (util/entity-type? :transaction-item))

(defn- belongs-to-trx?
  [{:transaction/keys [items]}]
  (fn [entity]
    (and (transaction-item? entity)
         (contains? (set (map :id items)) (:id entity)))))

(defn- any-item-deleted?
  [[before after]]
  (when (and before after)
    (let [remains? (comp (->> (:transaction/items after)
                              (map :id)
                              set)
                         :id)]
      (->> (:transaction/items before)
           (remove remains?)
           seq))))

(defn- any-item-added?
  [[before after]]
  (when (and before after)
    (let [existed? (comp (->> (:transaction/items before)
                              (map :id)
                              set)
                         :id)]
      (->> (:transaction/items after)
           (remove existed?)
           seq))))

(defn- propagate-current-items
  "Given a transaction, return a list of accounts and transaction items
  that will also be affected by the operation."
  [[before {:transaction/keys [transaction-date] :as after} :as change]]
  (let [entity (entities/find (:transaction/entity after))]
    (->> (:transaction/items after)
         (realize-accounts entity)
         (map #(assoc % :transaction/transaction-date transaction-date))
         (group-by (comp :id
                         :transaction-item/account))
         (mapcat (propagate-transaction-items
                   :as-of (dates/earliest
                            transaction-date
                            (:transaction/transaction-date before))
                   :delete? false
                   :force? (or (any-item-deleted? change)
                               (any-item-added? change)))))))

(defn- propagate-dereferenced-transaction-items
  [[before {:transaction/keys [items] :as after}]]
  (let [account-ids-after (->> items
                               (map (comp :id
                                          :transaction-item/account))
                               set)
        entity (-> (or after before)
                   :transaction/entity
                   entities/find)]
    (->> (:transaction/items before)
         (remove #(account-ids-after (-> % :transaction-item/account :id)))
         (realize-accounts entity)
         (group-by (comp :id
                         :transaction-item/account))
         (mapcat (propagate-transaction-items
                   :as-of (:transaction/transaction-date before)
                   :delete? true)))))

(defn- propagate-items
  "Given a transaction, return a list of accounts and transaction items
  that will also be affected by the operation."
  [change]
  (concat (propagate-current-items change)
          (propagate-dereferenced-transaction-items change)))

(defn- propagate-scheduled-transaction
  [{:transaction/keys [transaction-date]
    {:scheduled-transaction/keys [last-occurrence]
     :as sched-trx} :transaction/scheduled-transaction}]
  (when (and last-occurrence
             (t/before? last-occurrence transaction-date))
    (assoc sched-trx :scheduled-transaction/last-occurrence transaction-date)))

(defn- propagate-transaction
  [[_ {:as trx :transaction/keys [transaction-date]} :as change]]
  (let [{transaction-items true
         others false} (group-by (belongs-to-trx? trx)
                                 (propagate-items change))
        entity (-> (:transaction/entity trx)
                   entities/find
                   (dates/push-entity-boundary
                     :entity/transaction-date-range
                     transaction-date))
        updated-sched (propagate-scheduled-transaction trx)]
    (concat (filter identity
                    [entity
                     updated-sched])
            transaction-items
            others)))

(defn- propagate-lot-items
  "Returns the commodities whose shares are affected by a change to the lot
  items of a transaction (i.e., a trade or a transfer)"
  [[before after]]
  (let [[old-items new-items] (map :transaction/lot-items [before after])]
    (when (not= old-items new-items)
      (lots/propagate-lot-items (concat old-items new-items)))))

(defmethod prop/propagate :transaction
  [[before after :as change]]
  (concat (if after
            (propagate-transaction change)
            (concat (propagate-dereferenced-transaction-items change)
                    (map (fn [i] [::db/delete i])
                         (:transaction/items before))))
          (propagate-lot-items change)))

(defn- reconciled-items-for-trx
  "Returns the transaction's items that are part of a completed
  reconciliation. An item in a reconciliation in progress isn't reconciled
  yet, so it can still be changed or deleted."
  [{:as trx :keys [id]}]
  (when (util/live-id? id)
    (when-let [items (seq (entities/select
                            {:transaction/_self trx
                             :transaction-item/reconciliation [:!= nil]}
                            :entity-type :transaction-item))]
      (let [completed (->> (entities/select
                             {:id [:in (->> items
                                            (map (comp :id :transaction-item/reconciliation))
                                            distinct)]
                              :reconciliation/status :completed}
                             :omit-items? true)
                           (index-by :id))]
        (keep #(when-let [recon (completed (-> % :transaction-item/reconciliation :id))]
                 (assoc % :transaction-item/reconciliation recon))
              items)))))

(defmethod entities/before-delete :transaction
  [trx]
  (when (seq (reconciled-items-for-trx trx))
    (throw (IllegalStateException. "Cannot delete transaction with reconciled items")))
  trx)

(defn append-items
  "Given a list of transactions, return the same with the items appended.

  If any of the transactions already has items, the sequence is returned as-is."
  [transactions]
  (let [trxs (seq transactions)]
    (when trxs
      (if (some (comp seq :transaction/items) trxs)
        trxs
        (let [items (group-by :transaction-item/transaction
                              (entities/select #:transaction-item{:transaction [:in (map :id trxs)]}))]
          (map #(assoc % :transaction/items (items (:id %)))))))))

(defn- fetch-transaction-items
  [account]
  (map #(assoc % :transaction-item/account account)
       (entities/select {:transaction-item/account account}
                        :sort [:transaction/transaction-date
                               :transaction-item/index]
                        :select-also [:transaction/transaction-date])))

(defn- process-transaction-items
  [account entity items]
  (if items
    (->> items
         (re-index (-> account
                       (assoc :account/entity entity)
                       vector
                       realize-commodities
                       first)
                   initial-basis
                   {:force? true})
         (map #(update-in-if %
                             [:transaction-item/account]
                             util/->entity-ref)))
    [(assoc account
            :account/transaction-date-range nil
            :account/quantity 0M
            :account/value 0M)]))

(defn propagate-account-from-start
  [entity account]
  (let [items (fetch-transaction-items account)
        [{:account/keys [transaction-date-range]}
         :as updates] (process-transaction-items account entity items)
        updated (-> entity
                    (update-in [:entity/transaction-date-range]
                               #(apply dates/push-boundary
                                       %
                                       transaction-date-range))
                    entities/put)]
    (->> updates
         (partition-all 10)
         (mapcat entities/put-many)
         doall)
    updated))

(defn propagate-all
  [entity {:keys [progress-chan]}]
  {:pre [entity (map? entity)]}
  (let [accounts (entities/select {:account/entity entity})
        total (count accounts)
        notify-progress (if progress-chan
                          (fn [entity]
                            (a/go
                              (a/>! progress-chan
                                    {:import/record-type :propagation}))
                            entity)
                          identity)]

    (log/debugf "[propagation] process transactions for %s. %s account(s)"
                (:entity/name entity)
                total)

    (when progress-chan
      (a/go (a/>! progress-chan {:declaration/record-type :propagation
                                 :declaration/record-count total
                                 :import/record-type :declaration})))
    (->> accounts
         realize-commodities
         (interleave (map inc (range)))
         (partition-all 2)
         (map (fn [[index account]]
                (log/debugf "[propagation] starting account %s (%d of %d)"
                            (:account/name account)
                            index
                            total)
                account))
         (reduce (fn [entity account]
                   (notify-progress
                     (try
                       (propagate-account-from-start entity account)
                       (catch Exception e
                         (log/errorf e
                                     "[propagation] Unable to propagate account %s (%s) "
                                     (:account/name account)
                                     (:id account))
                         entity))))
                 entity))))

(prop/add-full-propagation propagate-all :priority 5)

(defn migrate-account
  "Moves all transaction items from from-account to to-account and updates the account quantities"
  [from-account to-account]
  {:pre [(id= (:account/entity from-account)
              (:account/entity to-account))]}
  (entities/update {:transaction-item/account (util/->entity-ref to-account)}
                   {:transaction-item/account (util/->entity-ref from-account)})
  (entities/put-many [(assoc from-account :account/quantity 0M)
                      (assoc to-account :account/quantity (:account/quantity from-account))]))

