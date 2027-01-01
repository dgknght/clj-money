(ns clj-money.import
  (:require [clojure.tools.logging :as log]
            [clojure.pprint :refer [pprint]]
            [clojure.java.io :as io]
            [clojure.string :as string]
            [clojure.core.async :as a]
            [clojure.set :refer [union]]
            [java-time.api :as t]
            [dgknght.app-lib.core :refer [uuid]]
            [clj-money.util :as util]
            [clj-money.otel :as otel :refer [with-tracing]]
            [clj-money.progress :as prog]
            [clj-money.images :as images]
            [clj-money.entities :as entities]
            [clj-money.entities.propagation :as prop]
            [clj-money.trading :as trading]
            [clj-money.accounts :refer [expense?
                                        polarize-quantity]]
            [clj-money.entities.accounts :as accounts]
            [clj-money.entities.lot-notes]))

(defmacro with-fatal-exceptions
  [& body]
  `(try
    ~@body
    (catch Exception e#
      (throw (ex-info (ex-message e#)
                      (assoc (ex-data e#) ::fatal? true)
                      e#)))))

(defmulti read-source
  "Reads the input streams and returns a channel of import records.

  The options are those of the import (:import/options)."
  (fn [source-type _inputs _options]
    source-type))

(defn- assoc-warning
  [ctx msg data]
  (log/warnf "[import] %s" msg)
  (update-in ctx
             [:progress :notifications]
             conj
             {:import/record-type :notification
              :notification/id (uuid)
              :notification/severity :warning
              :notification/message msg
              :notification/data data}))

(defn- remove-keys-by-ns
  [m ns]
  (with-meta
    (->> m
         (remove #(= ns (namespace (first %))))
         (into {}))
    (meta m)))

(defn- purge-import-keys
  [m]
  (remove-keys-by-ns m "import"))

(defn- update-account-relationships
  [context {:keys [id] :account/keys [parent]}]
  (if parent
    (-> context
        (update-in [:account-children (:id parent)] (fnil conj #{}) id)
        (assoc-in [:account-parents id] (:id parent)))
    context))

(defn- build-path
  [account accounts]
  (loop [a account
         path (:account/name account)]
    (if-let [parent (when-let [p (:account/parent a)]
                      (accounts (:id p)))]
      (recur parent (str (:account/name parent) "/" path))
      path)))

;; The import options that hold the path to an account
(def ^:private account-options
  [:lt-capital-gains-account
   :st-capital-gains-account
   :lt-capital-loss-account
   :st-capital-loss-account])

(defn- update-entity-investing-account
  [entity account {:as context :keys [accounts]}]
  (let [path (build-path account accounts)]
    (if-let [setting (->> (select-keys (get-in context [:import :import/options])
                                       account-options)
                          (filter #(= path (second %)))
                          ffirst)]
      (assoc-in entity
                [:entity/settings (keyword "settings" (name setting))]
                (util/->entity-ref account))
      entity)))

(defn- update-entity-default-commodity
  [entity {:keys [commodities]}]
  (if (get-in entity [:entity/settings :settings/default-commodity])
    entity
    (if-let [commodity (->> commodities
                            (filter #(= :currency (:commodity/type %)))
                            first)]
      (assoc-in entity
                [:entity/settings
                 :settings/default-commodity]
                (util/->entity-ref commodity))
      entity)))

(defn- update-entity-settings
  [context account]
  (update-in
    context
    [:entity]
    (fn [entity]
      (let [updated (-> entity
                        (update-entity-investing-account account context)
                        (update-entity-default-commodity context))]
        (if (= updated entity)
          entity
          (entities/put updated))))))

(defn- resolve-account-reference
  ([ctx] #(resolve-account-reference % ctx))
  ([{:as item :import/keys [account-id]} {:keys [account-ids accounts]}]
   (assoc item
          :transaction-item/account
          (-> account-id account-ids accounts))))

(defn- update-last-trx-dates
  [context {:transaction/keys [items transaction-date]}]
  (update-in context
             [:last-trx-dates]
             merge
             (->> items
                  (map #(vector (-> % :transaction-item/account :id)
                                 transaction-date))
                  (into {}))))

(defmulti ^:private import-transaction
  (fn [_ transaction]
    (log/debugf "[import] import-transaction %s" (:trade/action transaction :default))
    (:trade/action transaction)))

(defn- log-transaction
  [transaction transaction-type]
  (log/infof "[import] imported %s transaction on %s: \"%s\""
             transaction-type
             (:transaction/transaction-date transaction)
             (:transaction/description transaction))
  transaction)

(defmethod ^:private import-transaction :default
  [{:as ctx :keys [entity]} trx]
  (-> trx
      purge-import-keys
      (assoc :transaction/entity entity)
      entities/put
      (log-transaction "standard"))
  (update-last-trx-dates ctx trx))

(defn- inv-transaction-fee-info
  [{:transaction/keys [items]}]
  ; For a purchase
  ; - credit the cash account for the amount paid
  ; - debit the commodity account for the quantity of shares and the value of product of the shares and the price
  ; - debit the expense account the amount of the expense
  ; For a sale
  ; - credit the commodity account for the quantity of shares and the value of the product of the shares and the price
  ; - debit the cash account for the amount received
  ; - debit the expense account for the amount of the expense
  (when-let [exp-items (->> items
                            (filter (comp expense?
                                          :transaction-item/account))
                            seq)]
    [(->> exp-items
          (map :transaction-item/quantity)
          (reduce + 0M))
     (->> exp-items (map :transaction-item/account) first)])) ; NB if there is more than one fee to more than one account, this will lump it all to the first account

(defn- merge-system-tags
  [accounts {:account/keys [system-tags] :keys [id]}]
  (update-in accounts
             [id :account/system-tags]
             union
             system-tags))

(defn- apply-purchase-to-accounts
  [accounts {:trade/keys [account commodity-account]}]
  (-> accounts
      (merge-system-tags account)
      (merge-system-tags commodity-account)))

(defmethod ^:private import-transaction :buy
  [{:keys [account-ids accounts] :as context}
   {:trade/keys [shares value]
    :transaction/keys [transaction-date]
    :import/keys [commodity-account-id account-id]
    :as transaction}]
  (let [[fee fee-account] (inv-transaction-fee-info transaction)
        purchase (cond-> #:trade{:date transaction-date
                                 :shares shares
                                 :value value}
                   commodity-account-id (assoc :trade/commodity-account
                                               (-> commodity-account-id
                                                   account-ids
                                                   accounts))
                   account-id           (assoc :trade/account
                                               (-> account-id
                                                   account-ids
                                                   accounts))
                   fee                  (assoc :trade/fee fee
                                               :trade/fee-account fee-account))
        {trx :trade/transaction :as result} (trading/buy purchase)]
    (log-transaction trx "commodity purchase")
    (-> context
        (update-in [:accounts] apply-purchase-to-accounts result)
        (update-last-trx-dates trx))))

(defn- only-commodity
  [matches {:commodity/keys [symbol] :as commodity}]
  (when (< 1 (count matches))
    (throw (ex-info (format "The commodity \"%s\" is ambiguous; %d commodities have that symbol"
                            symbol
                            (count matches))
                    commodity)))
  (first matches))

; Commodities are keyed by exchange and symbol, and by symbol alone, and
; each key maps to every commodity that has it. When more than one commodity
; matches, the import stops rather than guessing which one is meant.
(defn- find-commodity
  [{:keys [commodities-by-symbol
           commodities-by-exchange-and-symbol]}
   {:commodity/keys [exchange symbol] :as commodity}]
  (or (only-commodity (get commodities-by-exchange-and-symbol [exchange symbol])
                      commodity)
      (only-commodity (get commodities-by-symbol symbol)
                      commodity)
      (throw (ex-info (format "Unable to find the commodity \"%s\"" symbol)
                      commodity))))

(defmethod ^:private import-transaction :sell
  [{:keys [account-ids accounts] :as context}
   {:as transaction
    :import/keys [commodity-account-id]
    :transaction/keys [transaction-date]
    :trade/keys [shares value]}]
  (let [[fee fee-account] (inv-transaction-fee-info transaction)
        sale (cond-> #:trade{:commodity-account (-> commodity-account-id
                                                    account-ids
                                                    accounts)
                             :date transaction-date
                             :shares shares
                             :value value}
               fee (assoc :trade/fee fee
                          :trade/fee-account fee-account))
        {trx :trade/transaction} (trading/sell sale)]
    (log-transaction trx "commodity sale")
    (update-last-trx-dates context trx)))

(defn- apply-transfer-to-accounts
  [accounts {:transfer/keys [from-account
                             from-commodity-account
                             to-account
                             to-commodity-account]}]
  (-> accounts
      (merge-system-tags from-account)
      (merge-system-tags from-commodity-account)
      (merge-system-tags to-account)
      (merge-system-tags to-commodity-account)))

(defmethod ^:private import-transaction :transfer
  [{:keys [account-ids accounts account-parents] :as context}
   {:transaction/keys [transaction-date]
    :transfer/keys [shares]
    :as imp}]
  (let [from-commodity-account (-> (:import/from-account-id imp) account-ids accounts)
        from-account (accounts (account-parents (:id from-commodity-account)))
        to-commodity-account (-> (:import/to-account-id imp) account-ids accounts)
        to-account (accounts (account-parents (:id to-commodity-account)))
        commodity (:account/commodity from-commodity-account)
        xfr #:transfer{:date transaction-date
                       :from-account from-account
                       :to-account to-account
                       :commodity commodity
                       :shares shares}
        _ (log/debugf "[import] transfer %s" xfr)
        {trx :transfer/transaction :as result} (trading/transfer xfr)]

    (log-transaction trx "commodity transfer")
    (-> context
        (update-in [:accounts] apply-transfer-to-accounts result)
        (update-last-trx-dates trx))))

(defmethod ^:private import-transaction :split
  [{:as context
    :keys [account-parents
           account-ids
           accounts
           entity]}
   {:as transaction
    :import/keys [commodity-account-id]}]
  ; this logic to adjust accounts may be specific to gnucash
  (let [items (remove (comp zero? :transaction-item/value)
                      (:transaction/items transaction))
        trx (when (seq items)
              (-> transaction
                  (select-keys [:transaction/transaction-date
                                :transaction/description])
                  (assoc :transaction/entity entity
                         :transaction/items items)))
        split-params (-> transaction
                         (select-keys [:split/date
                                       :split/shares-gained])
                         (assoc :split/account
                                {:id (-> commodity-account-id
                                         account-ids
                                         account-parents)}

                                :split/commodity
                                (-> commodity-account-id
                                    account-ids
                                    accounts
                                    :account/commodity)))
        note-key [(-> split-params :split/commodity :id)
                  (:split/date split-params)]
        existing (get-in context [:split-lot-notes note-key])
        result (trading/split (cond-> split-params
                                trx (assoc :split/transaction trx))
                              :lot-note existing)]
    (log-transaction (:split/transaction result) "commodity split")
    (cond-> context
      result (assoc-in [:split-lot-notes note-key]
                       (:split/lot-note result))

      (:split/transaction result)
      (update-last-trx-dates (:split/transaction result)))))

(defn- get-source-type
  [{:image/keys [content-type]}]
  (->> content-type
       (re-matches #"^application\/(.*)")
       second
       keyword))

(defn- ->input-stream
  [content]
  (-> content
      byte-array
      io/input-stream))

(defn- abort-for-missing-content
  "Ends an import whose source files can't be found in image storage,
  reporting it the way any other fatal error is reported. Returns the
  result of the import."
  [images {:keys [out-chan entity]}]
  (log/errorf "[import] content not found for images %s"
              (mapv (juxt :id :image/uuid) images))
  (let [notification {:import/record-type :notification
                      :notification/severity :fatal
                      :notification/message
                      (format "The source file is no longer available: %s"
                              (string/join ", " (map :image/original-filename images)))}]
    (when out-chan
      (a/>!! out-chan notification)
      (a/>!! out-chan {:import/record-type :termination-signal}))
    {:notifications [notification]
     :entity entity
     ::error-type "missing_content"}))

(defmulti import-record*
  (fn [_ record]
    (:import/record-type record)))

(defmethod import-record* :declaration
  [context _]
  context)

(defmethod import-record* :account
  [{:keys [entity account-ids accounts] :as context}
   {:import/keys [commodity id parent-id] :as account}]
  (with-fatal-exceptions
    (let [result (-> account
                     (assoc :account/entity entity
                            :account/commodity (find-commodity context commodity)
                            :account/parent (some-> parent-id account-ids accounts))
                     purge-import-keys
                     entities/put)]
      (log/infof "[import] imported account \"%s\": %s -> %s"
                 (:account/name result)
                 id
                 (:id result))
      (-> context
          (assoc-in [:account-ids id] (:id result))
          (assoc-in [:accounts (:id result)] result)
          (update-account-relationships result)
          (update-entity-settings result)))))

(defmethod import-record* :reconciliation
  [{:keys [account-ids] :as context}
   {:import/keys [id account-id include-children?] :as recon}]
  (if-let [new-id (account-ids account-id)]
    (let [created (-> recon
                      (assoc :reconciliation/balance 0M
                             :reconciliation/status :new
                             :reconciliation/account {:id new-id})
                      purge-import-keys
                      entities/put)]
      ; We'll use this map later to associate reconciled transaction
      ; items with this reconciliation
      (cond-> (assoc-in context [:reconciliation-ids id] (:id created))
        ; include-children? isn't saved with the reconciliation, so keep it
        ; until the reconciliation is finalized
        include-children? (update-in [:include-children-recons]
                                     (fnil conj #{})
                                     (:id created))))
    (assoc-warning
      context
      (format "Unable to resolve account %s for reconciliation on %s"
              account-id
              (:reconciliation/end-of-period recon))
      {:reconciliation recon})))

(defn- resolve-reconciliation-reference
  "Given an imported transaction item, if the import/reconciliation-id
  attribute identifies an imported reconciliation, add a
  transaction-item/reconciliation attribute."
  [{:as item :import/keys [reconciliation-id]} {:keys [reconciliation-ids]}]
  (if-let [id (get reconciliation-ids reconciliation-id)]
    (assoc item :transaction-item/reconciliation (util/->entity-ref id))
    item))

(defn- prepare-trx-items
  [trx ctx]
  (update-in trx
             [:transaction/items]
             (fn [items]
               (->> items
                    (remove #(zero? (:transaction-item/quantity %)))
                    (map (fn [item]
                           (-> item
                               (resolve-reconciliation-reference ctx)
                               (resolve-account-reference ctx)
                               purge-import-keys)))))))


(defn- after-last-trx?
  [{:transaction/keys [transaction-date items]} {:keys [last-trx-dates]
                                                 :or {last-trx-dates {}}}]
  (->> items
       (map (comp last-trx-dates
                  :id
                  :transaction-item/account))
       (filter identity)
       (every? #(t/not-after? % transaction-date))))

(defn- throw-out-of-order-trx
  [trx {:keys [accounts last-trx-dates]}]
  (let [t (-> trx
              (update-in [:transaction/items]
                         #(map (juxt
                                 (comp :account/name
                                       accounts
                                       :id
                                       :transaction-item/account)
                                 (comp last-trx-dates
                                       :id
                                       :transaction-item/account))
                               %))
              (select-keys [:transaction/transaction-date
                            :transaction/description
                            :transaction/items]))]
    (log/errorf "[import] Transaction out of order: %s" t)
    (throw (ex-info "Transaction out of order" t))))

(defmethod import-record* :transaction
  [ctx transaction]
  (with-fatal-exceptions

    (when-not (after-last-trx? transaction ctx)
      (throw-out-of-order-trx transaction ctx))

    (let [trx (prepare-trx-items transaction ctx)]
      (if (empty? (:transaction/items trx))
        (do
          (log/warnf "[import] Transaction with no items: %s" trx)
          (assoc-warning ctx "Transaction with no items" trx))
        (import-transaction ctx trx)))))

(defmethod import-record* :scheduled-transaction
  [{:keys [entity account-ids]
    :as context}
   sched-tran]
  (let [created (-> sched-tran
                    (assoc :scheduled-transaction/entity entity)
                    (update-in [:scheduled-transaction/items]
                               (fn [items]
                                 (map (fn [{:import/keys [account-id] :as i}]
                                        (-> i
                                            (assoc :scheduled-transaction-item/account
                                                   {:id (account-ids account-id)})
                                            purge-import-keys))
                                      items)))
                    purge-import-keys
                    entities/put)]
    (log/infof "[import] imported scheduled transaction %s"
               (:scheduled-transaction/description created)))
  context)

(defn- prepare-budget-item
  [item {:keys [account-ids]}]
  (if-let [account-id (account-ids (:import/account-id item))]
    (-> item
        (assoc :budget-item/account {:id account-id})
        purge-import-keys)
    (log/warnf "Unable to resolve account id for budget item %s" item)))

(defn- prepare-budget
  [budget {:keys [entity]}]
  (-> budget
      purge-import-keys
      (assoc :budget/entity entity)))

(defn- prepare-budget-items
  [budget context items]
  (->> items
       (map (comp #(prepare-budget-item % context)
                  #(assoc % :budget-item/budget budget)))
       (filter identity)
       (remove #(= 0M (reduce + (:budget-item/periods %))))
       (map #(update-in % [:budget-item/periods] vec))))

(defmethod import-record* :budget
  [context {:as budget :budget/keys [items]}]
  (let [imported (-> budget
                     (prepare-budget context)
                     (dissoc :budget/items)
                     entities/put)]
    (->> items
         (prepare-budget-items imported context)
         entities/put-many)
    (log/infof "[import] imported budget %s" (:budget/name imported))
    context))

(defmethod import-record* :price
  [ctx price]
  (let [price-key ((juxt :price/trade-date
                         :commodity/exchange
                         :commodity/symbol)
                   price)]
    (if (contains? (:seen-prices ctx) price-key)
      (do
        (log/debugf "[import] skipping duplicate price for %s on %s"
                    (:commodity/symbol price)
                    (:price/trade-date price))
        ctx)
      (do
        (-> price
            (select-keys [:price/trade-date :price/value])
            (assoc :price/commodity (find-commodity ctx price))
            entities/put)
        (update ctx :seen-prices (fnil conj #{}) price-key)))))

(defmethod import-record* :commodity
  [{:keys [entity] :as context} commodity]
  (with-fatal-exceptions "commodity"
    (let [{:commodity/keys [exchange symbol]
           :as created} (-> commodity
                            (assoc :commodity/entity entity
                                   :commodity/price-config {:price-config/enabled true}) ; TODO: read this from import source
                            purge-import-keys
                            entities/put)]
      (log/infof "[import] imported commodity %s (%s)"
                 (:commodity/name created)
                 symbol)
      (-> context
          (update-in [:commodities] (fnil conj []) created)
          (update-in [:commodities-by-symbol symbol] (fnil conj []) created)
          (update-in [:commodities-by-exchange-and-symbol [exchange symbol]] (fnil conj []) created)))))

(defn- ignore?
  [{:import/keys [ignore?]}]
  ignore?)

(defn- handle-ex
  [e record context]
  (let [data (ex-data e)
        msg {:import/record-type :notification
             :notification/id (uuid)
             :notification/severity (if (::fatal? data) :fatal :error)
             :notification/message (format "An error occurred while trying to save record of type \"%s\": %s"
                                           (name (:import/record-type record))
                                           (ex-message e))
             :notification/data {:record record
                                 :ex-data data}}]
    (log/errorf e "[import] errors saving record %s: %s"
                (pr-str record)
                (pr-str data))
    [(update-in context
                [:notifications]
                conj
                msg)
     msg]))

(defn- import-record
  [xf]
  (completing
    (fn [context record]
      (if (ignore? record)
        (xf context record)
        (try
          (xf (import-record* context record)
              record)
          (catch Exception e
            (apply xf (handle-ex e record context))))))))

(defn- fetch-reconciled-items
  [{:keys [id]}]
  (entities/select {:transaction-item/reconciliation {:id id}}))

(defn- reconciliation-error
  [e recon accounts]
  (let [account (-> recon
                    :reconciliation/account
                    :id
                    accounts
                    :account/name)]
    (log/errorf e "[import] Unable to reconcile account %s" account)
    {:import/record-type :notification
     :notification/severity :error
     :notification/message (format "Unable to reconcile account %s."
                                   account)}))

(defn- process-reconciliation
  [{:as recon :reconciliation/keys [account items]}
   {:keys [accounts]}]
  (try
    (let [balance (->> (or (seq items)
                           (fetch-reconciled-items recon))
                       (map (comp polarize-quantity
                                  #(update-in %
                                              [:transaction-item/account]
                                              (comp accounts :id))))
                       (reduce + 0M))]
      (-> recon
          (assoc :reconciliation/balance balance
                 :reconciliation/status :completed)
          entities/put))
    (log/debugf "[import] processed reconciliation for account %s"
                (:account/name account))
    {:import/record-type :finalize-reconciliation}
    ; AssertionError is caught along with Exception because a failed
    ; validation assertion affects only this reconciliation
    (catch Exception e
      (reconciliation-error e recon accounts))
    (catch AssertionError e
      (reconciliation-error e recon accounts))))

(defn- notify-reconciliation-finalization
  [out-chan]
  (if out-chan
    (fn [recon]
      (a/put! out-chan recon)
      recon)
    identity))

(defn- restore-include-children
  [{:keys [id] :as recon} {:keys [include-children-recons]}]
  (cond-> recon
    (contains? include-children-recons id)
    (assoc :reconciliation/include-children? true)))

(defn- process-reconciliations
  "Finalizes the imported reconciliations on another thread. Returns a
  channel that closes when they're finished, after receiving ::failed if
  they couldn't be finalized."
  [{:keys [entity accounts] :as ctx} out-chan]
  (let [reconciliations (entities/select
                          {:account/entity entity}
                          :entity-type :reconciliation)
        ch (a/promise-chan)]
    (a/thread
      (try
        (when out-chan
          (a/>!! out-chan {:declaration/record-type :finalize-reconciliation
                           :declaration/record-count (count reconciliations)
                           :import/record-type :declaration}))
        (mapv (comp (notify-reconciliation-finalization out-chan)
                    #(process-reconciliation % ctx)
                    #(restore-include-children % ctx)
                    #(update-in % [:reconciliation/account] (comp accounts :id)))
              reconciliations)
        (catch Throwable e
          (log/error e "[import] Unable to finalize reconciliations")
          ; The notification goes out before ::failed releases the caller,
          ; which sends the termination signal that ends the out-chan
          (when out-chan
            (a/>!! out-chan {:import/record-type :notification
                             :notification/severity :fatal
                             :notification/message "Unable to finalize reconciliations."}))
          (a/>!! ch ::failed))
        (finally
          (a/close! ch))))
    ch))

(defn- forward
  "Returns a transducer that places received values on the specified channel"
  [c]
  (fn [xf]
    (completing
      (if c
        (fn
          [acc v]
          (a/put! c v)
          (xf acc v))
        (fn [acc v]
          (xf acc v))))))

(defn progress-xf
  [tracker-or-import-or-id]
  (let [tracker (cond
                  (satisfies? prog/Tracker tracker-or-import-or-id)
                  tracker-or-import-or-id

                  (map? tracker-or-import-or-id)
                  (prog/tracker (:id tracker-or-import-or-id))

                  :else
                  (prog/tracker tracker-or-import-or-id))]
    (comp (remove (fn [{:import/keys [record-type]}]
                    (= :reconciliation record-type)))
          (map (fn [{:as r :import/keys [record-type]}]
                 (case record-type
                   :declaration
                   (prog/expect tracker
                                (:declaration/record-type r)
                                (:declaration/record-count r))

                   :notification
                   (if (= :fatal (:notification/severity r))
                     (prog/fail tracker (:notification/message r))
                     (prog/warn tracker (:notification/message r)))

                   :termination-signal
                   (prog/finish tracker)

                   (prog/increment tracker record-type))
                 r)))))

(defmulti filter-behavior
  (fn [record _state]
    (-> record meta :record-type)))

(defmethod filter-behavior :default
  [_record _state]
  :import)

(defmethod filter-behavior :sweep
  [& _]
  :ignore)

(defmethod filter-behavior :price
  [{:keys [trade-date] :as price} state]
  (let [cache-key (select-keys price [:symbol :exchange])
        last-trade-date (get-in @state [cache-key] (t/local-date 1000 1 1))]
    (or
      (when (t/before? last-trade-date
                       (t/minus trade-date
                                (t/months 1)))
        (swap! state assoc cache-key trade-date)
        :import)
      :ignore)))

(defn- filter-import
  "Returns a transducing fn that drops records that can be omitted"
  []
  (let [state (atom {})]
    (fn [xf]
      (completing
        (fn [acc record]
          (case (filter-behavior record state)
            :import (xf acc record)
            :ignore (xf acc (assoc record :import/ignore? true))))))))

; Import steps
; read input -> stream of records
; rebalance accounts -> stream of accounts (just counts?)
; process reconciliations -> stream of (just counts?)
;
; source => import record =>
;                            \
; imported-chan                => filter-for-progress => ->progress-record =>
;
; rebalance-chan                                  => ->progress-record =>  - =>  inc-progress => update-import
;                                                                         /
; reconcilations                                  => ->progress-record =>

; The source path does these things
; 1. import-record accepts the import record, writes the database record, passes on the database record
; 2. filt

(def ^:private reconciliation-timeout-ms (* 30 60 1000))

; Imports take from seconds to many minutes, beyond the range of
; otel/duration-buckets
(def ^:private import-duration
  (otel/histogram "import.duration"
                  :description "Duration of imports"
                  :unit "s"
                  :buckets [1 5 10 30 60 120 300 600 1200 1800 3600]))

(defn- count-record
  [ctx {:import/keys [record-type ignore?]}]
  (if (or ignore? (= :notification record-type))
    ctx
    (update-in ctx [::record-counts record-type] (fnil inc 0))))

(defn- import-records
  "Reads the records from the source files and saves them. Returns the
  import context, with ::abend? set if a fatal error stopped the import."
  [contents source-type {:keys [import entity out-chan]}]
  (with-tracing [span "import/records"]
    (let [result (->> (read-source source-type
                                   (map ->input-stream contents)
                                   (:import/options import))
                      (a/transduce
                        (comp (filter-import)
                              import-record
                              (forward out-chan))
                        (completing
                          (fn [ctx {:import/keys [record-type]
                                    :notification/keys [severity]
                                    :as record}]
                            (if (and (= :notification record-type)
                                     (= :fatal severity))
                              (reduced (assoc ctx ::abend? true))
                              (count-record ctx record))))
                        {:import import
                         :account-ids {}
                         :account-children {}
                         :account-parents {}
                         :reconciliation-ids {}
                         :notifications []
                         :sorted-trxs (sorted-map)
                         :entity entity})
                      a/<!!)]
      (doseq [[record-type c] (::record-counts result)]
        (otel/set-attribute span :import :records (name record-type) (long c)))
      result)))

(defn- finalize-reconciliations
  "Finalizes the imported reconciliations, waiting up to
  reconciliation-timeout-ms. Returns the error type if they fail or time
  out."
  [result {:keys [import out-chan]}]
  (with-tracing [span "import/reconciliations"]
    (let [t (a/timeout reconciliation-timeout-ms)
          [v c] (a/alts!! [(process-reconciliations result out-chan) t]
                          :priority true)]
      (cond
        (= c t)
        (do
          (log/errorf "[import] timed out waiting for reconciliations for %s"
                      (:import/entity-name import))
          (when out-chan
            (a/>!! out-chan {:import/record-type :notification
                             :notification/severity :fatal
                             :notification/message "Timed out waiting for reconciliations to finish."}))
          (otel/set-status span :error "Timed out")
          "timeout")

        (= ::failed v)
        (do
          (otel/set-status span :error "Unable to finalize reconciliations")
          "reconciliation_failed")

        :else
        (log/debugf "[import] finished processing reconciliations for %s"
                    (:import/entity-name import))))))

(defn- import-contents
  "Imports the source files, propagates the imported transactions and
  finalizes reconciliations. Returns the result of the import."
  [contents source-type {:keys [import out-chan] :as opts}]
  (let [result (import-records contents source-type opts)]
    (when (seq (:accounts result))
      (entities/put-many (vals (:accounts result))))
    (let [error-type (if (::abend? result)
                       "fatal"
                       (do
                         (with-tracing [_ "import/propagate"]
                           (prop/propagate-all (:entity result)
                                               {:progress-chan out-chan}))
                         (log/debugf "[import] data imported, start reconciliations for %s"
                                     (:import/entity-name import))
                         (finalize-reconciliations result opts)))]
      (when out-chan
        (a/>!! out-chan {:import/record-type :termination-signal}))
      (cond-> (select-keys result [:notifications :entity])
        error-type (assoc ::error-type error-type)))))

(defn- elapsed-seconds
  [started]
  (/ (- (System/nanoTime) started) 1e9))

(defn- run-import
  "Runs the import, tracing it and recording its duration. Returns the
  result of the import."
  [{:keys [images contents missing source-type entity] :as opts}]
  (with-tracing [span "import/data"]
    (let [attributes {"import.source_type" (name source-type)}
          started (System/nanoTime)]
      (otel/set-attribute span :import :source-type (name source-type))
      (otel/set-attribute span :import :file-count (long (count images)))
      (otel/set-attribute span :entity :id (str (:id entity)))
      (try
        (let [{::keys [error-type] :as result}
              (if (seq missing)
                (abort-for-missing-content missing opts)
                (import-contents contents source-type opts))]
          (when error-type
            (otel/set-attribute span :error :type error-type)
            (otel/set-status span
                             :error
                             (or (some #(when (= :fatal (:notification/severity %))
                                          (:notification/message %))
                                       (:notifications result))
                                 error-type)))
          (otel/record import-duration
                       (elapsed-seconds started)
                       (cond-> attributes
                         error-type (assoc "error.type" error-type)))
          (dissoc result ::error-type))
        (catch Exception e
          (otel/record import-duration
                       (elapsed-seconds started)
                       (assoc attributes "error.type" (.getName (class e))))
          (throw e))))))

(defn- import-data*
  [import-spec {:keys [out-chan]}]
  (let [user (-> import-spec :import/user entities/find)
        images (->> (:import/images import-spec)
                    (map :id)
                    entities/find-many)
        contents (mapv (comp images/get :image/uuid) images)
        entity ((some-fn entities/find-by entities/put)
                {:entity/user user
                 :entity/name (:import/entity-name import-spec)})
        wait-chan (a/promise-chan)]
    (log/infof "[import] Import process starting for \"%s\"."
               (:import/entity-name import-spec))
    ; The import blocks on I/O throughout, so it runs on its own thread
    ; rather than in a go block
    (a/thread
      (try
        (a/>!! wait-chan
               (run-import {:import import-spec
                            :images images
                            :contents contents
                            :missing (->> (map vector images contents)
                                          (remove second)
                                          (map first))
                            :source-type (get-source-type (first images))
                            :entity entity
                            :out-chan out-chan}))
        (finally
          (log/infof "[import] Import process has ended for \"%s\"."
                     (:import/entity-name import-spec))
          (a/close! wait-chan))))
    {:entity entity
     :wait-chan wait-chan}))

(defn import-data
  "Reads the contents from the specified input and saves
  the information using the specified storage. If an entity
  with the specified name is found, it is used, otherwise it
  is created"
  [import-spec & {:as opts :keys [atomic?]}]
  (if atomic?
    (throw (UnsupportedOperationException. "Atomic imports are not supported"))
    ; Changes aren't published during the import, which propagates
    ; everything at once after the records are saved.
    (binding [accounts/*express-validation* true
              entities/*publisher* nil]
      (import-data* import-spec opts))))
