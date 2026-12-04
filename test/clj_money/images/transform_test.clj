(ns clj-money.images.transform-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.java.io :as io]
            [clj-money.io :refer [read-bytes]]
            [clj-money.images.transform :as transform]))

(deftest get-the-dimensions-of-an-image
  (is (= {:width 750 :height 417}
         (transform/dimensions (read-bytes (io/file "fixtures/attachment.jpg"))))))

(deftest something-other-than-an-image-has-no-dimensions
  (is (nil? (transform/dimensions (.getBytes "%PDF-1.7")))
      "A PDF has none")
  (is (nil? (transform/dimensions (byte-array (map unchecked-byte [0xFF 0xD8 0xFF 0xE0 0x00]))))
      "A truncated image has none"))
