(ns clj-money.transactions
  (:require [clojure.set :refer [rename-keys
                                 intersection
                                 union
                                 difference]]
            [clojure.spec.alpha :as s]
            [clojure.pprint :refer [pprint]]
            #?(:clj [java-time.api :as t]
               :cljs [cljs-time.core :as t])
            [dgknght.app-lib.core :refer [update-in-if]]
            [clj-money.util :as util :refer [id=]]
            [clj-money.dates :as dates]
            [clj-money.decimal :as d :refer [d]]
            [clj-money.accounts :refer [polarize-quantity
                                        left-side?]]))

(defn item
  "Create and return a transaction item map"
  ([action account quantity]
   (item action account quantity nil))
  ([action account quantity value]
   (cond-> #:transaction-item{:action action
                              :account account
                              :quantity quantity}
     value (assoc :transaction-item/value value))))

(def ^:private val-or-qty
  (some-fn :transaction-item/value
           :transaction-item/quantity))

(defn sum-of-credits-equals-sum-of-debits?
  [{:transaction/keys [items]}]
  (let [{:keys [debit credit]}
        (->> items
             (map second)
             (group-by :transaction-item/action)
             (map #(update-in % [1] (fn [itms]
                                      (->> itms
                                           (map val-or-qty)
                                           (reduce d/+ 0M)))))
             (into {}))]
    (= debit credit)))

(s/def ::id (complement nil?))
(s/def ::entity-ref (s/keys :req-un [::id]))

(s/def :account-item/account ::entity-ref)
(s/def :account-item/quantity d/decimal?)
(s/def :account-item/action #{:debit :credit})
(s/def :account-item/memo (s/nilable string?))
; quantity can be infered and action will be set during normalization
(s/def ::account-item (s/keys :req [:account-item/account]
                              :opt [:account-item/memo
                                    :account-item/quantity
                                    :account-item/action]))

(s/def :transaction-item/quantity (s/and d/decimal? pos?))
(s/def :transaction-item/value (s/and d/decimal? pos?))
(s/def :transaction-item/debit-quantity (s/nilable (s/and d/decimal? pos?)))
(s/def :transaction-item/credit-quantity (s/nilable (s/and d/decimal? pos?)))
(s/def :transaction-item/account ::entity-ref)
(s/def :transaction-item/action #{:debit :credit})
(s/def :transaction-item/debit-item ::account-item)
(s/def :transaction-item/credit-item ::account-item)
(s/def :transaction-item/memo (s/nilable string?))
; The bank's ID for the transaction (OFX FITID), on the item in the account
; whose bank download it was imported from
(s/def :transaction-item/fit-id (s/nilable string?))
(s/def :transaction/entity ::entity-ref)
(s/def :transaction/transaction-date dates/local-date?)
(s/def :transaction/debit-account ::entity-ref)
(s/def :transaction/credit-account ::entity-ref)
(s/def :transaction/items (s/coll-of :clj-money.entities/transaction-item :min-count 1))
(s/def :transaction/memo (s/nilable string?))
(s/def :transaction/description string?)
(s/def :transaction/attachment-count (s/nilable
                                       (s/and integer?
                                              (complement neg?))))

; A transaction without a source was created by the user. :ingestion is read
; from a receipt or statement, :bank-import from a bank download.
(s/def :transaction/source (s/nilable #{:user :ingestion :bank-import}))
; Only ingested and imported transactions need to be reviewed. A rejected
; transaction is deleted, so there is no :rejected status.
(s/def :transaction/review-status (s/nilable #{:pending :accepted}))

(s/def ::common-transaction (s/keys :req [:transaction/entity
                                          :transaction/description
                                          :transaction/transaction-date]
                                    :opt [:transaction/memo
                                          :transaction/attachment-count
                                          :transaction/source
                                          :transaction/review-status]))

(s/def ::simple-transaction (s/merge ::common-transaction
                                     (s/keys :req [:transaction/quantity
                                                   :transaction/debit-account
                                                   :transaction/credit-account])))

(s/def ::unilateral-item (s/keys :req [:transaction-item/account
                                       :transaction-item/action
                                       :transaction-item/quantity]
                                 :opt [:transaction-item/memo]))
(s/def ::unilateral-items (s/coll-of ::unilateral-item :min-count 2))

(s/def ::bilateral-item (s/keys :req [:transaction-item/credit-item
                                      :transaction-item/debit-item
                                      :transaction-item/value]))
(s/def ::bilateral-items (s/coll-of ::bilateral-item :min-count 1))

(s/def :clj-money.entities/transaction-item
  (s/or :unilateral ::unilateral-item
        :bilateral ::bilateral-item))

(s/def :transaction/items (s/coll-of :clj-money.entities/transaction-item
                                     :min-count 1))

(s/def ::complex-transaction (s/merge ::common-transaction
                                      (s/keys :req [:transaction/items])))

(defn- just-map
  [x]
  (if (vector? x)
    (second x)
    x))

; When using s/conform, each item
; will have been conformed, so each entry
; in the list will be a tuple with
; the type of item in the 1st position
; and the item in the 2nd
(defn- valid-items?
  [spec items]
  (if (seq items)
    (->> items
         (map just-map)
         (s/valid? spec))
    true))

;; Structure identification specs (entity NOT required)
;; Used by transformation functions (->bilateral, ->unilateral, etc.)
(s/def ::trx-form-common (s/keys :req [:transaction/description
                                       :transaction/transaction-date]
                                 :opt [:transaction/memo
                                       :transaction/entity]))

(s/def ::trx-form-simple (s/merge ::trx-form-common
                                  (s/keys :req [:transaction/quantity
                                                :transaction/debit-account
                                                :transaction/credit-account])))

(s/def ::trx-form-complex (s/merge ::trx-form-common
                                   (s/keys :req [:transaction/items])))

(s/def ::trx-form-bilateral (s/and ::trx-form-complex
                                   (fn [{:transaction/keys [items]}]
                                     (valid-items? ::bilateral-items items))))

(s/def ::trx-form-unilateral (s/and ::trx-form-complex
                                    (fn [{:transaction/keys [items]}]
                                      (valid-items? ::unilateral-items items))
                                    sum-of-credits-equals-sum-of-debits?))

(s/def ::trx-form (s/or :simple ::trx-form-simple
                        :unilateral ::trx-form-unilateral
                        :bilateral ::trx-form-bilateral))

(s/def ::bilateral-transaction (s/and ::complex-transaction
                                      (fn [{:transaction/keys [items]}]
                                        (valid-items? ::bilateral-items items))))

(s/def ::unilateral-transaction (s/and ::complex-transaction
                                       (fn [{:transaction/keys [items]}]
                                         (valid-items? ::unilateral-items items))
                                       sum-of-credits-equals-sum-of-debits?))

(s/def ::transaction (s/or :simple ::simple-transaction
                           :unilateral ::unilateral-transaction
                           :bilateral ::bilateral-transaction))

(def account-items
  (juxt :transaction-item/debit-item
        :transaction-item/credit-item))

(defn accountified?
  "Returns true if the accountify fn has been applied to the transaction."
  [{:transaction/keys [account]}]
  (not (not account)))

(defn can-accountify?
  "Returns true if the transaction can be simplified (which
  means it has two items) or false if not (which means it
  has more). It assumes a valid transaction."
  [{:transaction/keys [items]}]
  (= 1
     (count (remove empty? items))))

(defn ensure-empty-item
  "Given an entryfied transaction, ensures that there is
  exactly one empty row"
  [transaction]
  (update-in transaction [:transaction/items] #(conj (vec (remove empty? %)) {})))

(defn tradify
  [{:transaction/keys [items] :as trx} {:keys [find-account find-commodity]}]
  (let [{:keys [trading tradable]} (->> items
                                        (map #(update-in % [:transaction-item/account] find-account))
                                        (mapcat (fn [item]
                                                  (map #(vector % item)
                                                       (-> item
                                                           :transaction-item/account
                                                           :account/system-tags))))
                                        (into {}))]
    (-> trx
        (rename-keys {:transaction/transaction-date :trade/trade-date})
        (assoc :trade/account (:transaction-item/account trading)
               :trade/commodity (when tradable
                                  (-> tradable
                                      :transaction-item/account
                                      :account/commodity
                                      find-commodity))
               :trade/shares (some :transaction-item/quantity [tradable trading])
               :trade/action (if (= :credit (:transaction-item/action trading))
                               :buy
                               :sell))
        (dissoc :transaction/items))))

(defn untradify
  [{:trade/keys [shares action account commodity] :as trade}
   {:keys [find-account-with-commodity]}]
  (let [tradable (find-account-with-commodity commodity)
        items (->> [:credit :debit]
                   (interleave (if (= :buy action)
                                 [account tradable]
                                 [tradable account]))
                   (partition 2)
                   (map #(hash-map :transaction-item/account (first %)
                                   :transaction-item/action (second %)
                                   :transaction-item/quantity shares)))]
    (-> trade
        (rename-keys {:trade/trade-date :transaction/transaction-date})
        (assoc :transaction/items items)
        (dissoc :trade/account :trade/shares :trade/action :trade/commodity))))

(defn trade->transfer
  "Converts a trade, as entered in the trade form with the transfer action,
  into a transfer of its shares from the trade account to the to-account"
  [{:trade/keys [date shares commodity account to-account]}]
  #:transfer{:date date
             :shares shares
             :commodity commodity
             :from-account account
             :to-account to-account})

(defn ->trade-price
  [{:trade/keys [shares value fee value-includes-fee? action]}]
  (let [fee (or fee d/zero)
        adj-value (cond
                    (not (and shares value)) nil
                    (not value-includes-fee?) value
                    (= :sell action)          (d/+ value fee)
                    :else                     (d/- value fee))]
    (when adj-value
      (d// adj-value shares))))

(defn- summarize-period
  [[start-date end-date] items]
  {:pre [(every? :transaction-item/polarized-quantity items)]}
  {:start-date start-date
   :end-date end-date
   :quantity (->> items
                  (filter #(dates/within? (:transaction/transaction-date %) start-date end-date))
                  (map :transaction-item/polarized-quantity)
                  (reduce d/+ (d 0)))})

(defn summarize-items
  [{:keys [period since as-of]
    :or {period [1 :month]}
    :as opts}
   items]
  {:pre [(:as-of opts)]}
  (->> (dates/ranges since
                     (dates/period period)
                     :inclusive true)
       (take-while (fn [[start _]]
                     (t/before? start as-of)))
       (map #(summarize-period % items))))

(defn append-balances
  "Given the balance before the first period and the summaries returned by
  summarize-items, adds the balance at the end of each period to its summary"
  [opening-balance summaries]
  (map (fn [summary balance]
         (assoc summary :balance balance))
       summaries
       (rest (reductions d/+ opening-balance (map :quantity summaries)))))

(defn value
  [{:transaction/keys [items]}]
  (let [sums (->> items
                  (filter :transaction-item/value)
                  (group-by :transaction-item/action)
                  (map (fn [[_ items]]
                         (->> items
                              (map :transaction-item/value)
                              (reduce + 0M))))
                  set)]
    (when (= 1 (count sums))
      (first sums))))

(defn balance-changes
  "Given unilateral transaction items, returns a map of account id to the net
  change the items make to that account's balance. The items' accounts must
  carry their types. Items still missing an account, an action, or a
  quantity, as while the transaction is being entered, are ignored."
  [items]
  (->> items
       (filter (every-pred :transaction-item/account
                           :transaction-item/action
                           :transaction-item/quantity))
       (reduce (fn [changes {:transaction-item/keys [account] :as item}]
                 (update-in changes
                            [(:id account)]
                            (fnil d/+ d/zero)
                            (polarize-quantity item)))
               {})))

(defn- simple->bilateral
  [{:transaction/keys [debit-account
                       debit-item
                       credit-account
                       credit-item
                       transaction-item
                       quantity]
    :as trx}]
  (-> trx
      (dissoc :transaction/debit-account
              :transaction/debit-item
              :transaction/credit-account
              :transaction/credit-item
              :transaction/transaction-item
              :transaction/quantity)
      (assoc :transaction/items
             [(merge
                transaction-item
                {:transaction-item/value quantity
                 :transaction-item/debit-item
                 (merge
                   debit-item
                   {:account-item/action :debit
                    :account-item/account debit-account
                    :account-item/quantity (polarize-quantity
                                             {:quantity quantity
                                              :account debit-account
                                              :action :debit})})
                 :transaction-item/credit-item
                 (merge
                   credit-item
                   {:account-item/action :credit
                    :account-item/account credit-account
                    :account-item/quantity (polarize-quantity
                                             {:quantity quantity
                                              :account credit-account
                                              :action :credit})})})])))

(defn- simple->unilateral
  [{:transaction/keys [debit-account credit-account quantity] :as trx}]
  (-> trx
      (dissoc :transaction/debit-account
              :transaction/credit-account
              :transaction/quantity)
      (assoc :transaction/items [{:transaction-item/quantity quantity
                                  :transaction-item/value quantity
                                  :transaction-item/action :debit
                                  :transaction-item/account debit-account}
                                 {:transaction-item/quantity quantity
                                  :transaction-item/value quantity
                                  :transaction-item/action :credit
                                  :transaction-item/account credit-account}])))

(defn- bilateral->simple
  [{[{:transaction-item/keys [debit-item
                              credit-item
                              value]}]
    :transaction/items
    :as trx}]
  ; The transaction has been conformed, so the items collection
  ; is a list of tuples like [:item-type item]
  (-> trx
      (dissoc :transaction/items)
      (assoc :transaction/debit-account (:account-item/account debit-item)
             :transaction/credit-account (:account-item/account credit-item)
             :transaction/quantity value)))

(defn- group-items-by-action
  [items]
  (update-vals
    (group-by :transaction-item/action items)
    (partial sort-by val-or-qty >)))

(def ^:private transaction->account-item-mappings
  {:transaction-item/quantity       :account-item/quantity
   :transaction-item/memo           :account-item/memo
   :transaction-item/action         :account-item/action
   :transaction-item/index          :account-item/index
   :transaction-item/balance        :account-item/balance
   :transaction-item/account        :account-item/account
   :transaction-item/reconciliation :account-item/reconciliation})

(defn- transaction->account-item
  [{:as item :transaction-item/keys [account action]}]
  (-> item
      (rename-keys transaction->account-item-mappings)
      (select-keys (conj (vals transaction->account-item-mappings) :id))
      (update-in [:account-item/quantity] #(polarize-quantity
                                             {:account account
                                              :quantity %
                                              :action action}))))

(defn- d+c
  "Combine two unilateral items of the same value into one bilateral item"
  [d c]
  (let [item-value (val-or-qty d)
        ids (intersection (:ids d) (:ids c))]
    (when (< 1 (count ids))
      (throw (ex-info "Unmatched item ids" {:debit d
                                            :credit c})))
    (cond->
      {:transaction-item/value item-value
       :transaction-item/debit-item (transaction->account-item d)
       :transaction-item/credit-item (transaction->account-item c)}
      (seq ids)
      (assoc :id (first ids)))))

(defn- merge-equals
  [[d & debits] [c & credits]]
  [(d+c d c)
   debits
   credits])

(defn- merge-partial-credit
  [[d & debits] [c & credits]]
  (let [d-val (val-or-qty d)
        c-val (val-or-qty c)
        d-qty (:transaction-item/quantity d)
        sliced-c (-> c
                     (update-in [:ids] intersection (:ids d))
                     (assoc :transaction-item/quantity d-qty
                            :transaction-item/value d-val))
        remaining-c (-> c
                        (update-in [:ids] difference (:ids d))
                        (update-in [:transaction-item/quantity] d/- d-qty)
                        (update-in [:transaction-item/value] (fnil d/- c-val) d-val))]
    [(d+c d sliced-c)
     debits
     (->> credits
          (cons remaining-c)
          (sort-by val-or-qty d/>))]))

(defn- merge-partial-debit
  [[d & debits] [c & credits]]
  (let [d-val (val-or-qty d)
        c-val (val-or-qty c)
        c-qty (:transaction-item/quantity c)
        sliced-d (-> d
                     (update-in [:ids] intersection (:ids c))
                     (assoc :transaction-item/quantity c-qty
                            :transaction-item/value c-val))
        remaining-d (-> d
                        (update-in-if [:ids] difference (:ids c))
                        (update-in [:transaction-item/quantity] d/- c-qty)
                        (update-in [:transaction-item/value] (fnil d/- d-val) c-val))]
    [(d+c sliced-d c)
     (->> debits
          (cons remaining-d)
          (sort-by val-or-qty d/>))
     credits]))

(defn- pluck-matches
  [out debits credits]
  (let [grouped (->> credits
                     (concat debits)
                     (filter :transaction-item/memo)
                     (reduce
                       (fn [r i]
                         (update-in
                           r
                           ((juxt (juxt val-or-qty
                                        :transaction-item/memo)
                                  :transaction-item/action)
                            i)
                           (fnil conj [])
                           i))
                       {})
                     (filter #(< 1 (count (val %)))))]
    (when (seq grouped)
      (let [[_ {[d] :debit [c] :credit}] (first grouped)]
        [(conj out (d+c d c))
         (remove #(= d %) debits)
         (remove #(= c %) credits)]))))

(defn- apply-slices
  [out debits credits]
  (let [d (val-or-qty (first debits))
        c (val-or-qty (first credits))
        [item ds cs] (cond
                       (= d c)
                       (merge-equals debits credits)

                       (d/< d c)
                       (merge-partial-credit debits credits)

                       :else
                       (merge-partial-debit debits credits))]
    [(conj out item)
     ds
     cs]))

(defn- merge-sides
  [out debits credits]
  (or (pluck-matches out debits credits)
      (apply-slices out debits credits)))

(defn- unilateral->bilateral-items
  [items]
  (let [grouped (group-items-by-action items)]
    (loop [out []
           debits (:debit grouped)
           credits (:credit grouped)]
      (cond
        (and (empty? debits)
             (empty? credits))
        out

        (or (empty? debits)
            (empty? credits))
        (throw (ex-info "Imbalanced transaction" {:items items}))

        :else
        (let [[o d c] (merge-sides out debits credits)]
          (recur o d c))))))

(defn- account->transaction-item
  "Converts an account-item into a transaction-item"
  [item]
  (-> item
      (rename-keys {:account-item/memo :transaction-item/memo
                    :account-item/account :transaction-item/account
                    :account-item/action :transaction-item/action
                    :account-item/quantity :transaction-item/quantity})
      (select-keys [:id
                    :transaction-item/memo
                    :transaction-item/action
                    :transaction-item/quantity
                    :transaction-item/account])
      (update-in [:transaction-item/quantity] d/abs)))

(defn- split-item
  "Takes a bilateral item and returns two unilateral items"
  [{:transaction-item/keys [debit-item
                            credit-item
                            value
                            memo]
    :keys [id]}]
  [(cond-> (-> debit-item
               account->transaction-item
               (assoc :transaction-item/value value))
     id   (assoc :ids #{id})
     memo (assoc :transaction-item/memo memo))
   (cond-> (-> credit-item
               account->transaction-item
               (assoc :transaction-item/value value))
     id (assoc :ids #{id})
     memo (assoc :transaction-item/memo memo))])

(defn- consolidate-items
  [items]
  (->> items
       (group-by (juxt (comp :id
                             :transaction-item/account)
                       :transaction-item/memo))
       (map (fn [[_ [i & is]]]
              (-> i
                  (update-in-if [:ids] #(apply union % (map :ids is)))
                  (update-in [:transaction-item/quantity]
                             d/+
                             (->> is
                                  (map :transaction-item/quantity)
                                  (reduce d/+ (d 0))))
                  (update-in [:transaction-item/value]
                             d/+
                             (->> is
                                  (map :transaction-item/value)
                                  (reduce d/+ (d 0)))))))))

(defn- bilateral->unilateral-items
  [items]
  (->> items
       (mapcat split-item)
       consolidate-items))

(defn- unilateral->bilateral
  [trx]
  (update-in trx
             [:transaction/items]
             unilateral->bilateral-items))

(defn- bilateral->unilateral
  [trx]
  (update-in trx
             [:transaction/items]
             bilateral->unilateral-items))

(defn- conform-trx
  [trx]
  (let [conformed (s/conform ::trx-form trx)]
    (when (vector? conformed)
      conformed)))

(defn ->bilateral
  [input]
  (let [[type] (conform-trx input)]
    (case type
      :simple (simple->bilateral input)
      :unilateral (unilateral->bilateral input)
      :bilateral input
      nil)))

(defn ->unilateral
  [input]
  (let [[type] (conform-trx input)]
    (case type
      :simple (simple->unilateral input)
      :bilateral (bilateral->unilateral input)
      :unilateral input
      nil)))

(defn simplify
  [input]
  (let [[type] (conform-trx input)]
    (case type
      :bilateral (when (= 1 (count (:transaction/items input)))
                   (bilateral->simple input))
      nil)))

(defn- account-item
  [action account value]
  #:account-item{:action action
                 :account account
                 :quantity (polarize-quantity
                             {:account account
                              :quantity value
                              :action action})})

(defn expand-account-item
  [{:transaction-item/keys [value
                            credit-account
                            credit-item
                            debit-account
                            debit-item]
    :as item}]
  (cond-> (dissoc item
                  :transaction-item/credit-account
                  :transaction-item/debit-account)
    credit-account
    (assoc :transaction-item/credit-item
           (account-item :credit credit-account value))

    debit-account
    (assoc :transaction-item/debit-item
           (account-item :debit debit-account value))

    credit-item
    (update-in [:transaction-item/credit-item]
               #(merge (account-item :credit
                                     (:account-item/account %)
                                     value)))

    debit-item
    (update-in [:transaction-item/debit-item]
               #(merge (account-item :debit
                                     (:account-item/account %)
                                     value)))))

(defn- entryfy-item
  [{:transaction-item/keys [quantity action] :as item}]
  (-> item
      (assoc :transaction-item/debit-quantity  (if (= :debit action) quantity nil)
             :transaction-item/credit-quantity (if (= :credit action) quantity nil))
      (dissoc :transaction-item/quantity
              :transaction-item/action)))

(defn entryfy
  "Accepts a unilateral transaction and returns the transaction
  with line items adjusted for easy entry, with no :action
  attribute, one :credit-quantity and one :debit-quantity"
  [transaction]
  (update-in transaction
             [:transaction/items]
             #(conj (mapv entryfy-item %)
                    {})))

(def ^:private has-quantity?
  (some-fn :transaction-item/debit-quantity
           :transaction-item/credit-quantity))

(def ^:private empty-item?
  (complement has-quantity?))

(defn- unentryfy-item
  [{:transaction-item/keys [debit-quantity credit-quantity] :as item}]
  (let [quantity (or debit-quantity credit-quantity)]
    (-> item
        (assoc :transaction-item/action (if debit-quantity
                                          :debit
                                          :credit)
               :transaction-item/quantity quantity
               :transaction-item/value quantity)
        (dissoc :transaction-item/debit-quantity
                :transaction-item/credit-quantity))))

(defn unentryfy
  "Reverses an entryfy operation"
  [trx]
  (update-in trx
             [:transaction/items]
             #(->> %
                   (remove empty-item?)
                   (mapv unentryfy-item))))

(defn accountify
  "Accepts a bilateral transaction with one line item and
  returns a simplified transaction vis a vis the specified
  account, with the amount polarized.

  If the transaction contains more or less than two items, an
  exception is thrown."
  ([ref-account]
   #(accountify % ref-account))
  ([{:as trx [item] :transaction/items} ref-account]
   {:pre [(can-accountify? trx)
          ref-account]}
   (let [f (if (id= ref-account
                    (-> item
                        :transaction-item/credit-item
                        :account-item/account))
             (juxt :transaction-item/credit-item
                   :transaction-item/debit-item)
             (juxt :transaction-item/debit-item
                   :transaction-item/credit-item))
         [this-item other-item] (f item)]
     (-> trx
         (assoc :transaction/other-account (:account-item/account other-item)
                :transaction/other-item (select-keys other-item [:id :account-item/memo])
                :transaction/account (:account-item/account this-item)
                :transaction/item (select-keys this-item [:id :account-item/memo])
                :transaction/quantity (:account-item/quantity this-item))
         (dissoc :transaction/items)))))

(defn unaccountify
  "Accepts an accountified transaction (with one quantity, one account, and
                                         one 'other' account) and returns a bilateral transaction"
  [trx]
  {:pre [(:transaction/account trx)]}
  ; accountified -> simple -> bilateral
  (let [trx (update trx :transaction/quantity #(or % d/zero))
        {:transaction/keys [quantity account]} trx
        renames (if (if (left-side? account)
                      (d/< d/zero quantity)
                      (d/< quantity d/zero))
                  {:transaction/account :transaction/debit-account
                       :transaction/other-account :transaction/credit-account
                       :transaction/item :transaction/debit-item
                       :transaction/other-item :transaction/credit-item}
                  {:transaction/account :transaction/credit-account
                       :transaction/other-account :transaction/debit-account
                       :transaction/item :transaction/credit-item
                       :transaction/other-item :transaction/debit-item})]
    (-> trx
        (rename-keys renames)
        (update-in [:transaction/quantity] d/abs)
        ->bilateral)))

(defn- accountified->items
  "Builds unilateral items from whatever accounts and quantity an accountified
  transaction has, without requiring it to be complete"
  [{:transaction/keys [account item other-account other-item quantity]}]
  (let [quantity (or quantity d/zero)
        account-action (if (and account
                                (if (left-side? account)
                                  (d/< d/zero quantity)
                                  (d/< quantity d/zero)))
                         :debit
                         :credit)
        other-action ({:debit :credit :credit :debit} account-action)
        ->item (fn [acct action {:account-item/keys [memo]}]
                 (cond-> #:transaction-item{:account acct
                                            :action action
                                            :quantity (when-not (d/zero? quantity)
                                                        (d/abs quantity))}
                   memo (assoc :transaction-item/memo memo)))]
    (cond-> []
      account (conj (->item account account-action item))
      other-account (conj (->item other-account other-action other-item)))))

(defn expand
  "Accepts an accountified transaction and returns it entryfied, for editing
  all of its items. A transaction that isn't complete yet keeps what has been
  entered: its date, description, memo, and an item for each account chosen."
  [trx]
  (entryfy
    (or (when ((every-pred :transaction/account
                           :transaction/other-account)
               trx)
          (some-> trx unaccountify ->unilateral))
        (-> trx
            (dissoc :transaction/account
                    :transaction/item
                    :transaction/other-account
                    :transaction/other-item
                    :transaction/transaction-item
                    :transaction/quantity)
            (assoc :transaction/items (accountified->items trx))))))
