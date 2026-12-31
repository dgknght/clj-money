(ns clj-money.entities.lots
  (:require [clojure.spec.alpha :as s]
            [java-time.api :as t]
            [dgknght.app-lib.validation :as v]
            [clj-money.util :as util]
            [clj-money.entities :as entities]
            [clj-money.entities.commodities :as commodities]
            [clj-money.entities.propagation :as prop]))

(defn- asset-account?
  [account]
  (= :asset
     (:account/type (entities/resolve-ref account))))
(v/reg-msg asset-account? "%s must be an asset")

(s/def :lot/account (s/and ::entities/entity-ref
                           asset-account?))
(s/def :lot/commodity ::entities/entity-ref)
(s/def :lot/purchase-date t/local-date?)
(s/def ::entities/lot (s/keys :req [:lot/account
                                  :lot/commodity
                                  :lot/purchase-date]))

(defn- remove-summary
  "Removes the values that are derived from the lot items (see
  clj-money.lots). They were once stored with the lot, and the values that
  are still in the database are out of date."
  [lot]
  (dissoc lot
          :lot/purchase-price
          :lot/shares-purchased
          :lot/shares-owned))

(defmethod entities/before-save :lot
  [lot & _]
  (remove-summary lot))

(defmethod entities/after-read :lot
  [lot & _]
  (remove-summary lot))

(defn- recalc-commodities
  [commodity-refs]
  (->> commodity-refs
       (map util/->entity-ref)
       distinct
       (mapv (comp commodities/with-shares-owned
                   entities/find))))

(defmethod prop/propagate :lot
  [[before after]]
  ; Recalculate both commodities, as a lot may have moved from one to another
  (->> [before after]
       (keep :lot/commodity)
       recalc-commodities))

(defn propagate-lot-items
  "Returns the commodities of the lots to which the lot items belong, with
  the shares owned recalculated"
  [lot-items]
  (when-let [ids (->> lot-items
                      (map (comp :id :lot-item/lot))
                      distinct
                      seq)]
    (->> (entities/select {:id [:in ids]} :entity-type :lot)
         (map :lot/commodity)
         recalc-commodities)))

(defmethod prop/propagate :lot-item
  [change]
  (propagate-lot-items (filter identity change)))
