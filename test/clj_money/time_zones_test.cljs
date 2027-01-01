(ns clj-money.time-zones-test
  (:require [cljs.test :refer [deftest is]]
            [clj-money.time-zones :as time-zones]))

(deftest list-the-time-zones
  (let [zones (time-zones/all)]
    (is (some #{"America/Chicago"} zones)
        "The zones known to the browser are included")
    (is (some #{"UTC"} zones)
        "UTC is included")
    (is (some #{(time-zones/current)} zones)
        "The browser's own time zone is included")
    (is (= (sort (distinct zones)) zones)
        "The zones are sorted, without duplicates")))
