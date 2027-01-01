(ns clj-money.entities.imports
  (:require [clojure.pprint :refer [pprint]]
            [clojure.spec.alpha :as s]
            [dgknght.app-lib.validation :as v]
            [clj-money.db :as db]
            [clj-money.dates :as dates]
            [clj-money.util :as util]
            [clj-money.entities :as entities]
            [clj-money.entities.propagation :as prop])
  (:import java.time.DateTimeException))

(defn- time-zone-exists?
  [{{:keys [time-zone]} :import/options}]
  (or (nil? time-zone)
      (try
        (some? (dates/zone-id time-zone))
        (catch DateTimeException _
          false))))
(v/reg-spec time-zone-exists? {:message "%s is not a known time zone"
                               :path [:import/options :time-zone]})

(s/def :import/entity-name string?)
(s/def :import/images (s/coll-of ::entities/entity-ref :min-count 1))
(s/def :import/user ::entities/entity-ref)
(s/def :import/options (s/nilable (s/map-of keyword? string?)))
(s/def ::entities/import (s/and (s/keys :req [:import/user
                                              :import/entity-name
                                              :import/images]
                                        :opt [:import/options
                                              :import/progress])
                                time-zone-exists?))

(defmethod entities/before-save :import
  [imp]
  (dissoc imp :import/entity-exists?))

(defn- entity-exists?
  [{:import/keys [user entity-name]}]
  (< 0 (entities/count #:entity{:user user
                              :name entity-name})))

(defmethod entities/after-read :import
  [imp _]
  (assoc imp :import/entity-exists? (entity-exists? imp)))

(defmethod prop/propagate :import
  [[{:import/keys [images]} after]]
  (when-not after
    (map (comp (partial vector ::db/delete)
               (util/entity-type :image))
         images)))
