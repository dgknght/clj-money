(ns clj-money.api.scheduled-transactions
  (:refer-clojure :exclude [update])
  (:require [clojure.pprint :refer [pprint]]
            [clojure.set :refer [rename-keys]]
            [java-time.api :as t]
            [dgknght.app-lib.api :as api]
            [dgknght.app-lib.test-assertions]
            [dgknght.app-lib.core :refer [index-by
                                          parse-bool
                                          update-in-if]]
            [clj-money.authorization :refer [authorize
                                             allow?
                                             +scope]
             :as authorization]
            [clj-money.dates :as dates]
            [clj-money.util :as util]
            [clj-money.comparatives :as comparatives]
            [clj-money.entities :as entities]
            [clj-money.scheduled-transactions :as sched-trans]
            [clj-money.authorization.scheduled-transactions :as sched-trans-auth]))

(defmulti^:private parse-date-param type)

(defmethod parse-date-param ::util/string
  [s]
  (dates/unserialize-local-date s))

(defmethod parse-date-param ::util/vector
  [[oper & vs]]
  (apply vector oper (map parse-date-param vs)))

(defn- ->criteria
  [{:keys [params authenticated]}]
  (-> params
      (rename-keys {:entity-id :entity})
      (util/qualify-keys :scheduled-transaction)
      (update-in [:scheduled-transaction/entity] util/->entity-ref)
      (update-in-if [:scheduled-transaction/enabled] parse-bool)
      comparatives/symbolize
      (update-in-if [:scheduled-transaction/end-date] parse-date-param)
      (update-in-if [:scheduled-transaction/start-date] parse-date-param)
      (select-keys [:scheduled-transaction/entity
                    :scheduled-transaction/enabled
                    :scheduled-transaction/end-date
                    :scheduled-transaction/start-date])
      (+scope :scheduled-transaction authenticated)))

(defn- select-options []
  {:nil-replacements
   {:scheduled-transaction/end-date (t/local-date 9999 12 31)
    :scheduled-transaction/start-date (t/minus (t/local-date) (t/days 1))}})

(defn- index
  [req]
  (-> req
      ->criteria
      (entities/select (select-options))
      api/response))

(defn- refine-item
  [item]
  (-> item
      (update-in-if [:scheduled-transaction-item/quantity] bigdec)
      (update-in-if [:scheduled-transaction-item/action] util/ensure-keyword)))

(defn- extract-sched-tran
  [{:keys [params]}]
  (-> params
      (select-keys [:scheduled-transaction/start-date
                    :scheduled-transaction/end-date
                    :scheduled-transaction/enabled
                    :scheduled-transaction/last-occurrence
                    :scheduled-transaction/date-spec
                    :scheduled-transaction/period
                    :scheduled-transaction/entity
                    :scheduled-transaction/description
                    :scheduled-transaction/memo
                    :scheduled-transaction/items])
      (update-in-if [:scheduled-transaction/start-date] dates/ensure-local-date)
      (update-in-if [:scheduled-transaction/end-date] dates/ensure-local-date)
      (update-in-if [:scheduled-transaction/period 1] util/ensure-keyword)
      (update-in-if [:scheduled-transaction/date-spec :days] #(->> %
                                                                   (map util/ensure-keyword)
                                                                   set))
      (update-in-if [:scheduled-transaction/items] (partial map refine-item))))

(defn- create
  [{:keys [params authenticated] :as req}]
  (-> req
      extract-sched-tran
      (assoc :scheduled-transaction/entity {:id (:entity-id params)})
      (authorize ::authorization/create authenticated)
      entities/put
      api/creation-response))

(defn- find-and-authorize
  [{:keys [params authenticated]} action]
  (-> params
      (select-keys [:id])
      (+scope :scheduled-transaction authenticated ::authorization/manage)
      entities/find-by
      (authorize action authenticated)))

(defn- update
  [req]
  (or (some-> (find-and-authorize req ::authorization/update)
              (merge (extract-sched-tran req))
              entities/put
              api/response)
      api/not-found))

(defn- delete
  [req]
  (if-let [sched-tran (find-and-authorize req ::authorization/destroy)]
    (do
      (entities/delete sched-tran)
      (api/response))
    api/not-found))

(defn- put-many
  [entities]
  (if (seq entities)
    (entities/put-many entities)
    []))

(defn- mass-realize-accounts
  [trxs]
  (let [accounts (->> trxs
                      (mapcat :scheduled-transaction/items)
                      (map (comp :id :scheduled-transaction-item/account))
                      set
                      vec
                      entities/find-many
                      (index-by :id))]
    (map (fn [trx]
           (update-in trx
                      [:scheduled-transaction/items]
                      (fn [items]
                        (map #(update-in %
                                         [:scheduled-transaction-item/account]
                                         (comp accounts :id))
                             items))))
         trxs)))

(defn- realize-accounts
  [trx]
  (first (mass-realize-accounts [trx])))

(defn- wrap-through
  "Parses the optional through param, rejecting the request if it is present
  but is not a valid date, instead of falling back to the default"
  [handler]
  (fn [{:as req :keys [params]}]
    (if (contains? params :through)
      (if-let [through (dates/parse-local-date (:through params))]
        (handler (assoc-in req [:params :through] through))
        api/bad-request)
      (handler req))))

(defn- realize
  [{:as req {:keys [through]} :params}]
  (or (some-> (find-and-authorize req ::sched-trans-auth/realize)
              realize-accounts
              (sched-trans/realize :through through)
              put-many
              (->> (filter (util/entity-type? :transaction))
                   (sort-by :transaction/transaction-date t/before?))
              api/creation-response)
      api/not-found))

(defn- fetch-entity
  [{:keys [params authenticated]}]
  (some-> {:id (:entity-id params)}
          (+scope :entity authenticated)
          (entities/find-by :entity-type :entity)))

(defn- enabled
  "Returns the enabled scheduled transactions that are active today or, given a
  through date, those that start on or before it. The latter includes any that
  have already ended, as they may have unrealized occurrences from before the
  end date."
  [req & {:keys [through]}]
  (when-let [entity (fetch-entity req)]
    (entities/select
      (merge #:scheduled-transaction{:entity (util/->entity-ref entity)
                                     :enabled true}
             (if through
               #:scheduled-transaction{:start-date [:<= through]}
               #:scheduled-transaction{:start-date [:<= (t/local-date)]
                                       :end-date [:>= (t/local-date)]}))
      (select-options))))

(defn- mass-realize
  [{:as req :keys [authenticated] {:keys [through]} :params}]
  (if-let [ready (enabled req :through through)]
    (->> ready
         (filter (allow? ::sched-trans-auth/realize authenticated))
         mass-realize-accounts
         (mapcat #(sched-trans/realize % :through through))
         put-many
         (filter (util/entity-type? :transaction))
         (sort-by :transaction/transaction-date t/before?)
         api/creation-response)
    api/not-found))

(defn- add-next-occurrence
  [sched-tran]
  (assoc sched-tran
         :scheduled-transaction/next-occurrence
         (sched-trans/next-transaction-date sched-tran)))

(defn- count-records
  [{:as req :keys [authenticated params]}]
  (if-let [enabled-trxs (enabled req)]
    (let [pending? (parse-bool (:pending params))
          filters (cond-> [(allow? ::sched-trans-auth/realize authenticated)]
                    pending? (conj sched-trans/pending?))
          include? (apply every-pred filters)]
      (->> enabled-trxs
           (map add-next-occurrence)
           (filter include?)
           count
           (hash-map :count)
           api/response))
    api/not-found))

(def routes
  [["entities/:entity-id/scheduled-transactions"
    ["" {:get {:handler index}
         :post {:handler create}}]
    ["/count" {:get {:handler count-records}}]
    ["/realize" {:post {:handler mass-realize
                         :middleware [wrap-through]}}]]
   ["scheduled-transactions/:id"
    ["" {:patch {:handler update}
         :delete {:handler delete}}]
    ["/realize" {:post {:handler realize
                         :middleware [wrap-through]}}]]])
