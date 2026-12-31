(ns clj-money.api.lots
  (:require [clojure.pprint :refer [pprint]]
            [clojure.set :refer [rename-keys]]
            [dgknght.app-lib.core :refer [update-in-if]]
            [dgknght.app-lib.api :as api]
            [clj-money.util :as util]
            [clj-money.lots :as lots]
            [clj-money.authorization :refer [+scope]]
            [clj-money.authorization.lots]))

(defn- extract-criteria
  [{:keys [params]}]
  (-> (:criteria params)
      (merge (dissoc params :criteria))
      (select-keys [:account-id :commodity-id])
      (update-in-if [:account-id] (fn [x]
                                    (if (sequential? x)
                                      [:in (map util/->entity-ref x)]
                                      (util/->entity-ref x))))
      (update-in-if [:commodity-id] util/->entity-ref)
      (rename-keys {:account-id :lot/account
                    :commodity-id :lot/commodity})))

(defn index
  [{:as req :keys [authenticated params]}]
  (-> req
      extract-criteria
      (+scope :lot authenticated)
      (lots/select :sort [[:lot/purchase-date :asc]]
                   :open? (boolean (:non-zero-shares params)))
      api/response))

(def routes
  [["accounts/:account-id/lots" {:get {:handler index}}]
   ["lots" {:get {:handler index}}]])
