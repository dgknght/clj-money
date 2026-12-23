(ns clj-money.formats
  (:require [clojure.walk :refer [postwalk]]
            [clojure.pprint :refer [pprint]]
            [camel-snake-kebab.core :refer [->camelCase
                                            ->kebab-case]]
            [clj-money.util :as util]))

(def ^:private strip-ns
  (comp keyword name))

; Not every map is keyed by keywords: :account/allocations, for example, is
; keyed by account ID. Leave other keys as they are; the JSON encoder writes
; them as strings.
(defn- ->json-key
  [k]
  (if (keyword? k)
    (->camelCase (strip-ns k))
    k))

(defn- edn-map->json
  [{:as m :keys [id]}]
  (let [type (util/dominant-ns m)]
    (cond-> (-> m
                (dissoc :id)
                (update-keys ->json-key))
      type (assoc :_type type)
      id (assoc :id id))))

(defn edn->json
  [input]
  (postwalk (fn [x]
              (if (map? x)
                (edn-map->json x)
                x))
            input))

(defn- +ns
  [n]
  (let [n-str (name n)]
    (fn [k]
      (keyword n-str (name k)))))

; JSON keys are always strings, so an integer key written by edn->json, such
; as an account ID in :account/allocations, comes back as a keyword like :101
(defn- integer-key?
  [k]
  (and (keyword? k)
       (nil? (namespace k))
       (re-matches #"\d+" (name k))))

(defn- restore-integer-keys
  [m]
  (update-keys m #(if (integer-key? %)
                    (parse-long (name %))
                    %)))

(defn- json-map->edn
  [{:as m :keys [id]}]
  (if-let [type (:_type m)]
    (cond-> (-> m
                (dissoc :_type :id)
                (update-keys (comp (+ns type)
                                   ->kebab-case)))
      id (assoc :id id))
    (restore-integer-keys m)))

(defn json->edn
  [input]
  (postwalk (fn [x]
              (if (map? x)
                (json-map->edn x)
                x))
            input))
