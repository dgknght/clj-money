(ns clj-money.api.audit-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [java-time.api :as t]
            [lambdaisland.uri :refer [map->query-string]]
            [dgknght.app-lib.web :refer [path]]
            [dgknght.app-lib.test-assertions]
            [dgknght.app-lib.test]
            [clj-money.factories.user-factory]
            [clj-money.api.test-helper :refer [parse-body request]]
            [clj-money.test-context :refer [basic-context
                                            with-context
                                            find-user
                                            find-account
                                            find-commodity
                                            find-lot
                                            find-transaction-item]]
            [clj-money.test-helpers :refer [reset-db]]
            [clj-money.trading :as trading]
            [clj-money.web.test-handler :refer [app]]))

(use-fixtures :each reset-db)

(def ^:private lot-context
  (conj basic-context
        #:commodity{:name "Apple"
                    :entity "Personal"
                    :symbol "AAPL"
                    :exchange :nasdaq
                    :type :stock}
        #:account{:name "IRA"
                  :entity "Personal"
                  :type :asset
                  :commodity "USD"
                  :system-tags #{:trading}}
        #:trade{:type :purchase
                :entity "Personal"
                :account "IRA"
                :commodity "AAPL"
                :shares 10M
                :value 1500M
                :date (t/local-date 2020 1 15)}))

(def ^:private transaction-item-context
  (conj basic-context
        #:transaction{:transaction-date (t/local-date 2020 1 1)
                      :entity "Personal"
                      :description "Paycheck"
                      :quantity 1000M
                      :debit-account "Checking"
                      :credit-account "Salary"}))

(defn- get-lot-audit
  [email]
  (let [lot (find-lot ["IRA" "AAPL" (t/local-date 2020 1 15)])]
    (-> (request :get (str (path :api :entities (:id lot) :audit)
                           "?"
                           (map->query-string {:attr "lot/shares-purchased"}))
                 :user (find-user email))
        app
        parse-body)))

(defn- get-transaction-item-audit
  [email]
  (let [item (find-transaction-item [(t/local-date 2020 1 1) 1000M "Checking"])]
    (-> (request :get (str (path :api :entities (:id item) :audit)
                           "?"
                           (map->query-string {:attr "transaction-item/memo"}))
                 :user (find-user email))
        app
        parse-body)))

(deftest a-user-can-get-lot-audit
  (with-context lot-context
    (let [{:as response :keys [parsed-body]} (get-lot-audit "john@doe.com")]
      (is (http-success? response))
      (is (seq-of-maps-like? [{:value 10M}] parsed-body)
          "The response body contains the history of the shares purchased"))))

(deftest a-lot-audit-includes-splits
  (with-context lot-context
    (trading/split #:split{:date (t/local-date 2020 2 1)
                           :commodity (find-commodity "AAPL")
                           :account (find-account "IRA")
                           :shares-gained 10M})
    (is (seq-of-maps-like? [{:value 10M}
                            {:value 20M}]
                           (:parsed-body (get-lot-audit "john@doe.com"))))))

(deftest a-user-cannot-get-lot-audit-for-anothers-entity
  (with-context lot-context
    (is (http-not-found? (get-lot-audit "jane@doe.com")))))

(deftest a-user-can-get-transaction-item-audit
  (with-context transaction-item-context
    (let [{:as response :keys [parsed-body]} (get-transaction-item-audit "john@doe.com")]
      (is (http-success? response))
      (is (sequential? parsed-body)
          "The response body is a sequence"))))

(deftest a-user-cannot-get-transaction-item-audit-for-anothers-entity
  (with-context transaction-item-context
    (is (http-not-found? (get-transaction-item-audit "jane@doe.com")))))
