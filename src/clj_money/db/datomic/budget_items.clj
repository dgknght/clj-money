(ns clj-money.db.datomic.budget-items
  (:require [clojure.pprint :refer [pprint]]
            [dgknght.app-lib.core :refer [update-in-if]]
            [clj-money.util :as util]
            [clj-money.db.datomic :as datomic]))

(defmethod datomic/deconstruct :budget-item
  [{:as budget-item :budget-item/keys [budget]}]
  (cond-> [(dissoc budget-item :budget-item/budget)]
    budget (conj [:db/add (:id budget) :budget/items (:id budget-item)])))

(defn- set-kw-ns
  [m n]
  (update-keys m (comp #(keyword n %)
                       name)))

(defn- strip-kw-ns
  [m]
  (update-keys m (comp keyword name)))

(defn- stash-spec
  "Moves the id of the spec into the metadata, along with the attributes the
  spec had when it was read, so that the same spec can be updated on save"
  [{:as m :budget-item/keys [spec]}]
  (-> m
      (vary-meta assoc :spec (when spec
                               {:id (:id spec)
                                :attributes (keys (dissoc spec :id))}))
      (update-in-if [:budget-item/spec] dissoc :id)))

(defn- restore-spec-id
  [{:as m :budget-item/keys [spec]}]
  (let [spec-id (-> m meta :spec :id)]
    (if (and spec spec-id)
      (assoc-in m [:budget-item/spec :id] spec-id)
      m)))

(defn spec-retractions
  "Returns the datoms needed to remove what is no longer part of the
  item's spec: the whole spec if it has been set to nil, or else the
  attributes that the spec had when it was read but doesn't have now"
  [{:as item :budget-item/keys [spec]}]
  (when-let [{:keys [id attributes]} (-> item meta :spec)]
    (cond
      spec
      (->> attributes
           (remove #(some? (get spec %)))
           (map #(vector :db/retract id (keyword "budget-item-spec" (name %)))))

      (contains? item :budget-item/spec)
      [[:db/retractEntity id]])))

; TODO: Should we just use the same ns as in datomic?
(defmethod datomic/before-save :budget-item
  [budget-item]
  (-> budget-item
      (update-in-if [:budget-item/periods] pr-str)
      (update-in-if [:budget-item/spec] set-kw-ns "budget-item-spec" )
      (update-in-if [:budget-item/spec]
                    update-in
                    [:id]
                    (fnil identity (util/temp-id)))
      restore-spec-id))

(defmethod datomic/after-read :budget-item
  [budget-item]
  (-> budget-item
      (update-in-if [:budget-item/periods] read-string)
      (update-in-if [:budget-item/spec] strip-kw-ns)
      stash-spec))
