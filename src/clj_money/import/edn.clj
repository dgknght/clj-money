(ns clj-money.import.edn
  (:require [clojure.java.io :refer [reader]]
            [clojure.edn :as edn]
            [clojure.core.async :as a]
            [clj-money.core :refer [edn-readers]]
            [clj-money.import :refer [read-source]])
  (:import [java.util.zip GZIPInputStream]))

(defn- read-input
  [input]
  (edn/read-string {:readers edn-readers}
                   (-> (GZIPInputStream. input)
                       reader
                       slurp)))

(defmethod read-source :edn
  [_ inputs _options]
  (->> inputs
       (mapcat read-input)
       a/to-chan!))
