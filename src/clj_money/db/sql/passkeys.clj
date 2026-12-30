(ns clj-money.db.sql.passkeys
  (:require [java-time.api :as t]
            [dgknght.app-lib.core :refer [update-in-if]]
            [clj-money.db.sql :as sql]))

; Timestamps are read as local date-times in the JVM's zone (see
; next.jdbc.date-time/read-as-local in clj-money.db.sql.types)
(defn- ->instant
  [local-date-time]
  (t/instant (t/zoned-date-time local-date-time (t/zone-id))))

(defmethod sql/after-read :passkey
  [passkey]
  (-> passkey
      (update-in-if [:passkey/created-at] ->instant)
      (update-in-if [:passkey/last-used-at] ->instant)))
