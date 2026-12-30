(ns clj-money.base64-test
  (:require [clojure.test :refer [deftest is]]
            [clj-money.base64 :as base64]))

(def ^:private content
  (byte-array [-5 -1 -2 0]))

(deftest encode-bytes
  (is (= "+//+AA==" (base64/encode content))))

(deftest encode-bytes-for-a-url
  (is (= "-__-AA" (base64/encode-url content))))

(deftest decode-bytes-from-a-url
  (is (= (seq content)
         (seq (base64/decode-url "-__-AA")))))
