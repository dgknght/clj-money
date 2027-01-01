(ns clj-money.time-zones
  "The time zones known to the browser"
  (:require [goog.object :as gobj]))

(defn current
  "Returns the name of the browser's time zone, e.g. America/Chicago"
  []
  (gobj/get (.resolvedOptions (js/Intl.DateTimeFormat.))
            "timeZone"))

(defn- supported
  []
  ; Older browsers don't have this function
  (when (gobj/get js/Intl "supportedValuesOf")
    (js-invoke js/Intl "supportedValuesOf" "timeZone")))

(defn all
  "Returns the sorted names of the time zones that can be selected.

  The browser's list can omit UTC and the browser's own time zone."
  []
  (->> (supported)
       (cons (current))
       (cons "UTC")
       (filter identity)
       distinct
       sort))
