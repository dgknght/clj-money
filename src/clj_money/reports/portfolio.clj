(ns clj-money.reports.portfolio
  (:require [dgknght.app-lib.core :refer [index-by
                                          update-in-if]]
            [clj-money.entities :as entities]
            [clj-money.util :refer [id=]]
            [clj-money.accounts :refer [system-tagged?]]
            [clj-money.reports :as rpt]))

(defn- held?
  "An account is held when it has cash or shares of a commodity, either
  directly or through its children. An account without a value (because the
  entity has no transactions) is not."
  [{:account/keys [total-value]}]
  (and total-value
       (not (zero? total-value))))

(defn- fetch-commodities
  "Returns the commodities of the entity by id, with the default commodity
  marked with :commodity/default? and named Cash"
  [{:as entity :entity/keys [settings]}]
  (->> (entities/select {:commodity/entity entity})
       (map (fn [c]
              (if (id= c (:settings/default-commodity settings))
                (assoc c
                       :commodity/name "Cash"
                       :commodity/default? true)
                c)))
       (index-by :id)))

(defn- summarize-lot
  [lot]
  (select-keys lot [:id
                    :lot/purchase-date
                    :lot/shares-purchased
                    :lot/shares-owned
                    :lot/cost-basis
                    :lot/value
                    :lot/gain]))

(defn- summarize-account
  "Returns only what is needed to aggregate the account"
  [account]
  (-> account
      (select-keys [:id
                    :account/name
                    :account/type
                    :account/parent
                    :account/system-tags
                    :account/commodity
                    :account/shares-purchased
                    :account/shares-owned
                    :account/cost-basis
                    :account/value
                    :account/gain
                    :account/lots])
      (update-in [:account/commodity] select-keys [:id
                                                   :commodity/name
                                                   :commodity/symbol
                                                   :commodity/default?])
      (update-in-if [:account/lots] #(mapv summarize-lot %))))

(defn report
  "Returns the data for a portfolio report based on the options:
    entity    - The entity for which a report is to be generated (required)
    as-of     - The date for which a report is to be generated. Defaults to today

  The result is a flat sequence of the trading accounts, and the commodity
  accounts within them, that hold anything, with their values and lots. Use
  clj-money.reports.portfolio-aggregation/aggregate to turn it into the rows
  of the report."
  [{:keys [entity] :as options}]
  {:pre [(:entity options)]}
  (let [commodities (fetch-commodities entity)]
    (->> (entities/select {:account/entity entity
                           :account/type :asset
                           #_:account/system-tags #_[:&& #{:trading :tradable}]})
         (filter (some-fn (system-tagged? :tradable)
                          (system-tagged? :trading))) ; TODO: Make the system tag query above work
         (map #(update-in % [:account/commodity] (comp commodities :id)))
         (map (fn [account]
                (if (system-tagged? account :trading)
                  (dissoc account :account/parent)
                  account)))
         (rpt/valuate-accounts options)
         (filter held?)
         (mapv summarize-account))))
