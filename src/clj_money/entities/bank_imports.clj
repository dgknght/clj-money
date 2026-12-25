(ns clj-money.entities.bank-imports
  (:require [clojure.spec.alpha :as s]
            [dgknght.app-lib.core :refer [update-in-if]]
            ; prints dates as edn the reader reads back
            [clj-money.core]
            [clj-money.entities :as entities]))

(s/def :bank-import/account ::entities/entity-ref)
(s/def :bank-import/status #{:pending :processing :ready :posted :failed})
(s/def :bank-import/plan (s/nilable (s/coll-of map? :kind vector?)))
(s/def :bank-import/error (s/nilable string?))

; The import's entity is its account's
(s/def ::entities/bank-import (s/keys :req [:bank-import/account
                                            :bank-import/status]
                                      :opt [:bank-import/plan
                                            :bank-import/error]))

; The plan is stored as edn, so it keeps its shape (dates, decimals and
; account refs) in either storage
(defmethod entities/before-save :bank-import
  [bank-import]
  (update-in-if bank-import [:bank-import/plan] pr-str))

(defmethod entities/after-read :bank-import
  [bank-import _]
  (update-in-if bank-import [:bank-import/plan] read-string))
