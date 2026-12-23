(ns clj-money.formats-test
  (:require #?(:clj [clojure.test :refer [deftest is]]
               :cljs [cljs.test :refer [deftest is]])
            [clj-money.formats :as fmts]))

(deftest convert-edn-to-json
  (is (= {:id 101
          :firstName "John"
          :lastName "Doe"
          :_type :user}
         (fmts/edn->json
           {:id 101
            :user/first-name "John"
            :user/last-name "Doe"}))
      "A 1-level map get updated keys")
  (is (= {:name "Personal"
          :settings {:inventoryMethod :fifo
                     :_type :settings}
          :_type :entity}
         (fmts/edn->json
           {:entity/name "Personal"
            :entity/settings {:settings/inventory-method :fifo}}))
      "A nested map also gets updated keys")
  (is (= {:name "IRA"
          :allocations {101 50M
                        102 50M}
          :_type :account}
         (fmts/edn->json
           #:account{:name "IRA"
                     :allocations {101 50M
                                   102 50M}}))
      "Non-keyword keys are left as they are"))

(deftest convert-json-to-edn
  (is (= {:id 101
          :user/first-name "John"
          :user/last-name "Doe"}
         (fmts/json->edn
           {:id 101
            :firstName "John"
            :lastName "Doe"
            :_type :user}))
      "A 1-level map get updated keys")
  (is (= {:entity/name "Personal"
          :entity/settings {:settings/inventory-method :fifo}}
         (fmts/json->edn
           {:name "Personal"
            :settings {:inventoryMethod :fifo
                       :_type :settings}
            :_type :entity}))
      "A nest map also gets updated keys")
  (is (= {:id 1}
         (fmts/json->edn {:id 1}))
      "A map with just an ID is returned as-is")
  (is (= #:account{:name "IRA"
                   :allocations {101 50
                                 102 50}}
         (fmts/json->edn
           {:name "IRA"
            :allocations {:101 50
                          :102 50}
            :_type :account}))
      "Numeric keys are restored as integers"))
