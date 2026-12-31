(ns clj-money.api.audit
  (:require [dgknght.app-lib.api :as api]
            [clj-money.db :as db :refer [unserialize-id]]
            [clj-money.authorization :refer [authorize]
             :as authorization]
            [clj-money.accounts :refer [acquisition?]]
            [clj-money.entities :as entities]
            [clj-money.lots :as lots]
            [clj-money.authorization.lots]
            [clj-money.authorization.transaction-items]))

(defn- find-and-auth
  [{:keys [path-params authenticated]}]
  (some-> path-params
          :id
          unserialize-id
          entities/find
          (authorize ::authorization/show authenticated)))

;; The lot attributes that are derived from the item that acquired the shares
(def ^:private acquisition-attributes
  {:lot/shares-purchased :lot-item/shares
   :lot/purchase-price :lot-item/price})

(defn- fetch-history
  [entity attr]
  (if-let [item-attr (acquisition-attributes attr)]
    (if-let [item (->> (lots/items [entity])
                       (filter acquisition?)
                       first)]
      (db/history (db/storage) (:id item) item-attr)
      [])
    (db/history (db/storage) (:id entity) attr)))

(defn- index
  [{:keys [params] :as req}]
  (if-let [entity (find-and-auth req)]
    (api/response (fetch-history entity (keyword (:attr params))))
    api/not-found))

(def routes
  ["entities/:id/audit"
   {:get {:handler index}}])
