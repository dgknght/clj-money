(ns clj-money.api.transactions-test
  (:require [clojure.test :refer [use-fixtures deftest is testing]]
            [clojure.pprint :refer [pprint]]
            [java-time.api :as t]
            [clj-factory.core :refer [factory]]
            [dgknght.app-lib.web :refer [path]]
            [dgknght.app-lib.test-assertions]
            [clj-money.dates :refer [serialize-local-date]]
            [clj-money.formats :as fmt]
            [clj-money.util :as util]
            [clj-money.api.util :refer [+query]]
            [clj-money.entities :as entities]
            [clj-money.lots :as lots]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.api.test-helper :refer [parse-body
                                               request
                                               jsonize-decimals]]
            [clj-money.factories.user-factory]
            [clj-money.test-context :refer [with-context
                                            find-user
                                            find-entity
                                            find-account
                                            find-transaction
                                            find-transaction-item]]
            [clj-money.test-helpers :refer [reset-db]]
            [clj-money.web.test-handler :refer [app]]))

(use-fixtures :each reset-db)

(def ^:private context
  (conj (mapv #(factory :user {:user/email %})
              ["john@doe.com" "jane@doe.com"])
        #:entity{:name "Personal"
                 :user "john@doe.com"}
        #:entity{:name "Business"
                 :user "jane@doe.com"}
        #:commodity{:name "US Dollar"
                    :entity "Personal"
                    :symbol "USD"
                    :type :currency}
        #:account{:name "Checking"
                  :entity "Personal"
                  :type :asset}
        #:account{:name "Salary"
                  :entity "Personal"
                  :type :income}))

(def ^:private existing-context
  (conj context
        #:transaction{:description "Paycheck"
                      :entity "Personal"
                      :transaction-date (t/local-date 2016 2 1)
                      :memo "Pre-existing transaction"
                      :quantity 1000M
                      :debit-account "Checking"
                      :credit-account "Salary"}))

(defn- get-a-list
  [email & {:keys [content-type
                   query]
            :or {content-type "application/edn"
                 query {:transaction-date-on-or-after "2016-02-01"
                        :transaction-date-before "2016-03-01"}}}]
  (-> (request :get (+query (path :api
                                  :entities
                                  (:id (find-entity "Personal"))
                                  :transactions)
                            query)
               :content-type content-type
               :user (find-user email))
      app
      parse-body))

(defn- assert-successful-list
  [{:as response :keys [parsed-body]}
   & {:keys [expected]
      :or {expected [#:transaction{:transaction-date (t/local-date 2016 02 01)
                                   :description "Paycheck"
                                   :memo "Pre-existing transaction"
                                   :value 1000.0M}]}}]
  (is (http-success? response))
  (is (seq-of-maps-like? expected
                         (jsonize-decimals parsed-body))
      "The response contains the transaction for the specified entity in the specified date range"))

(defn- assert-blocked-list
  [{:as response :keys [parsed-body]}]
  (is (http-success? response))
  (is (empty? parsed-body) "The body is empty"))

(deftest a-user-can-get-transactions-in-his-entity
  (with-context existing-context
    (testing "default format (edn)"
      (assert-successful-list (get-a-list "john@doe.com")))
    (testing "json format"
      (assert-successful-list
        (get-a-list "john@doe.com" :content-type "application/json")
        :expected [{:description "Paycheck"
                    :transactionDate "2016-02-01"
                    :memo "Pre-existing transaction"
                    :value "1,000.00"
                    :_type "transaction"}]))))

(deftest a-user-can-filter-transactions-by-creation-timestamp
  (with-context existing-context
    (testing "query with results"
      (let [{:keys [parsed-body]} (get-a-list
                                    "john@doe.com"
                                    :query {:created-at-or-after "2020-01-01"})]
        (is (seq-of-maps-like? [{:transaction/description "Paycheck"}]
                               parsed-body))))
    (testing "query with no results"
      (let [{:keys [parsed-body]} (get-a-list
                                    "john@doe.com"
                                    :query {:created-at-or-after (serialize-local-date (t/plus (t/local-date) (t/days 1)))})]
        (is (empty? parsed-body))))))

(deftest a-user-cannot-get-transactions-in-anothers-entity
  (with-context existing-context
    (assert-blocked-list (get-a-list "jane@doe.com"))))

(deftest a-user-can-search-transactions-by-description-with-no-date-specified
  (with-context existing-context
    (assert-successful-list (get-a-list "john@doe.com" :query {:description "pay"}))))

(deftest a-user-can-search-transactions-by-quantity
  (with-context existing-context
    (assert-successful-list (get-a-list "john@doe.com" :query {:quantity "1000"}))))

(deftest a-user-can-search-transactions-by-account
  (with-context existing-context
    (assert-successful-list
      (get-a-list "john@doe.com" :query {:account-id (:id (find-account "Checking"))}))))

(deftest a-user-cannot-search-transactions-in-anothers-entity
  (with-context existing-context
    (assert-blocked-list (get-a-list "jane@doe.com" :query {:description "pay"}))))

(def ^:private pending-context
  (conj existing-context
        #:transaction{:description "Kroger"
                      :entity "Personal"
                      :transaction-date (t/local-date 2016 2 2)
                      :quantity 10M
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :source :ingestion
                      :review-status :pending}))

(deftest a-user-can-get-the-transactions-awaiting-review-in-his-entity
  (with-context pending-context
    (assert-successful-list
      (get-a-list "john@doe.com" :query {:review-status "pending"})
      :expected [#:transaction{:description "Kroger"
                               :review-status :pending}])))

(deftest a-user-cannot-get-the-transactions-awaiting-review-in-anothers-entity
  (with-context pending-context
    (assert-blocked-list
      (get-a-list "jane@doe.com" :query {:review-status "pending"}))))

(defn- count-pending
  [email]
  (-> (request :get (+query (path :api
                                  :entities
                                  (:id (find-entity "Personal"))
                                  :transactions
                                  :count)
                            {:review-status "pending"})
               :user (find-user email))
      app
      parse-body))

(deftest a-user-can-count-the-transactions-awaiting-review-in-his-entity
  (with-context pending-context
    (let [{:as response :keys [parsed-body]} (count-pending "john@doe.com")]
      (is (http-success? response))
      (is (= {:count 1} parsed-body)
          "The response has the number of transactions awaiting review"))))

(deftest a-user-cannot-count-the-transactions-awaiting-review-in-anothers-entity
  (with-context pending-context
    (let [{:as response :keys [parsed-body]} (count-pending "jane@doe.com")]
      (is (http-success? response))
      (is (= {:count 0} parsed-body)
          "The transactions in the other user's entity aren't counted"))))

(defn- get-a-list-by-item
  [email]
  (let [item (find-transaction-item [(t/local-date 2016 2 1) 1000M "Checking"])]
    (-> (request :get (+query (path :api :transactions)
                              {:transaction-item-id (:id item)})
                 :user (find-user email))
        app
        parse-body)))

(deftest a-user-can-get-a-transaction-by-item-id
  (with-context existing-context
    (assert-successful-list (get-a-list-by-item "john@doe.com"))))

(deftest a-user-cannot-get-a-transaction-by-item-id-in-anothers-entity
  (with-context existing-context
    (assert-blocked-list (get-a-list-by-item "jane@doe.com"))))

(defn- get-a-transaction
  [email & {:keys [content-type]
            :or {content-type "application/edn"}}]
  (let [transaction (find-transaction [(t/local-date 2016 2 1) "Paycheck"])]
    (-> (request :get (path :api
                            :transactions
                            (:id transaction))
                 :content-type content-type
                 :user (find-user email))
        app
        parse-body)))

(defn- assert-successful-get
  [{:as response :keys [parsed-body]}
   & {:keys [expected]
      :or {expected #:transaction{:transaction-date (t/local-date 2016 02 01)
                                  :description "Paycheck"
                                  :memo "Pre-existing transaction"
                                  :value 1000.0M}}}]
  (is (http-success? response))
  (is (comparable? expected (jsonize-decimals parsed-body))
      "The response body contains the transaction details"))

(defn- assert-blocked-get
  [response]
  (is (http-not-found? response)))

(deftest a-user-can-get-a-transaction-from-his-entity
  (with-context existing-context
    (testing "default format (edn)"
      (assert-successful-get (get-a-transaction "john@doe.com")))
    (testing "json format"
      (assert-successful-get
        (get-a-transaction "john@doe.com" :content-type "application/json")
        :expected {:transactionDate "2016-02-01"
                   :description "Paycheck"
                   :memo "Pre-existing transaction"
                   :value "1,000.00"}))))

(deftest a-user-cannot-get-a-transaction-from-anothers-entity
  (with-context existing-context
    (assert-blocked-get (get-a-transaction "jane@doe.com"))))

(defn- create-a-simple-transaction
  [email & {:keys [content-type]
            :or {content-type "application/edn"}}]
  (let [entity (find-entity "Personal")
        checking (find-account "Checking")
        salary (find-account "Salary")
        body #:transaction{:description "Paycheck"
                           :transaction-date (t/local-date 2016 03 02)
                           :memo "Seems like there should be more"
                           :debit-account {:id (:id checking)}
                           :credit-account {:id (:id salary)}
                           :quantity 1000M}
        response (-> (request :post (path :api
                                         :entities
                                         (:id entity)
                                         :transactions)
                              :user (find-user email)
                              :content-type content-type
                              :body body)
                     app
                     parse-body)
        retrieved (entities/select #:transaction{:entity entity
                                                :transaction-date (t/local-date 2016 3 2)})]
    [response retrieved]))

(defn- create-a-transaction
  [email & {:keys [content-type body]
            :or {content-type "application/edn"}}]
  (let [entity (find-entity "Personal")
        checking (find-account "Checking")
        salary (find-account "Salary")
        default-body #:transaction{:description "Paycheck"
                                   :transaction-date (t/local-date 2016 03 02)
                                   :memo "Seems like there should be more"
                                   :items [#:transaction-item{:action :debit
                                                              :account (util/->entity-ref checking)
                                                              :quantity 1000M}
                                           #:transaction-item{:action :credit
                                                              :account (util/->entity-ref salary)
                                                              :quantity 1000M}]}
        request-body (or body default-body)
        response (-> (request :post (path :api
                                          :entities
                                          (:id entity)
                                          :transactions)
                              :user (find-user email)
                              :content-type content-type
                              :body request-body)
                     app
                     parse-body)]
    [response (entities/select #:transaction{:entity entity
                                             :transaction-date (t/local-date 2016 3 2)})]))

(defn- assert-successful-create
  [[{:as response :keys [parsed-body]} retrieved]
   & {:keys [expected-response]
      :or {expected-response #:transaction{:description "Paycheck"
                                           :transaction-date (t/local-date 2016 3 2)
                                           :memo "Seems like there should be more"}}}]
  (is (http-success? response))
  (is (comparable? expected-response parsed-body)
      "The created transaction is returned in the response")
  (let [expected #:transaction{:description "Paycheck"
                               :transaction-date (t/local-date 2016 3 2)
                               :memo "Seems like there should be more"}]
    (is (seq-with-map-like? expected retrieved)
        "The created transaction can be retrieved from the database")))

(defn- assert-blocked-create
  [[response retrieved]]
  (is (http-not-found? response))
  (is (seq-with-no-map-like? #:transaction{:description "Paycheck"
                                           :transaction-date (t/local-date 2016 3 2)
                                           :memo "Seems like there should be more"}
                             retrieved)
      "The transaction is not created"))

(deftest a-user-can-create-a-transaction-in-his-entity
  (with-context context
    (testing "default format (edn)"
      (assert-successful-create (create-a-transaction "john@doe.com")))
    (testing "json format"
      (let [checking (find-account "Checking")
            salary (find-account "Salary")]
        (assert-successful-create
          (create-a-transaction "john@doe.com"
                                :content-type "application/json"
                                :body {:description "Paycheck"
                                       :transactionDate "2016-03-02"
                                       :memo "Seems like there should be more"
                                       :items [{:action "debit"
                                                :account {:id (:id checking)}
                                                :quantity 1000
                                                :_type "transaction-item"}
                                               {:action "credit"
                                                :quantity 1000
                                                :account {:id (:id salary)}
                                                :_type "transaction-item"}]
                                       :_type "transaction"})
          :expected-response {:description "Paycheck"
                              :transactionDate "2016-03-02"
                              :memo "Seems like there should be more"
                              :_type "transaction"})))))

(deftest a-user-cannot-create-a-transaction-in-aothers-entity
  (with-context context
    (assert-blocked-create (create-a-transaction "jane@doe.com"))))

(deftest a-user-can-create-a-simple-transaction-in-his-entity
  (with-context context
    (assert-successful-create (create-a-simple-transaction "john@doe.com"))))

(deftest a-user-cannot-create-a-simple-transaction-in-aothers-entity
  (with-context context
    (assert-blocked-create (create-a-simple-transaction "jane@doe.com"))))

(defn- update-a-transaction
  [email & {:keys [content-type body]
            :or {content-type "application/edn"}}]
  (let [transaction (find-transaction [(t/local-date 2016 2 1)
                                       "Paycheck"])
        response (-> (request :patch (path :api
                                           :transactions
                                           (:id transaction))
                              :user (find-user email)
                              :content-type content-type
                              :body (or body
                                        (merge transaction
                                               {:transaction/description
                                                "Just got paid today"})))
                     app
                     parse-body)]
    [response (entities/find-by
                (select-keys transaction
                             [:id
                              :transaction/transaction-date]))]))

(defn- assert-successful-update
  [[{:as response :keys [parsed-body]} retrieved]
   & {:keys [expected
             expected-response]
      :or {expected #:transaction{:description "Just got paid today"
                                  :transaction-date (t/local-date 2016 2 1)
                                  :memo "Pre-existing transaction"}}}]
  (is (http-success? response))
  (is (comparable? (or expected-response
                       expected)
                   parsed-body)
      "The updated transaction is returned in the response")
  (is (comparable? expected retrieved)
      "The transaction is updated in the database"))

(defn- assert-blocked-update
  [[response retrieved]]
  (is (http-not-found? response))
  (is (comparable? #:transaction{:description "Paycheck"
                                 :transaction-date (t/local-date 2016 2 1)
                                 :memo "Pre-existing transaction"}
                   retrieved)
      "The transaction is not updated"))

(deftest a-user-can-update-a-transaction-in-his-entity
  (with-context existing-context
    (testing "default format (edn)"
      (assert-successful-update (update-a-transaction "john@doe.com")))
    (testing "json format"
      (let [transaction (find-transaction [(t/local-date 2016 2 1) "Paycheck"])]
        (assert-successful-update
          (update-a-transaction "john@doe.com"
                                :content-type "application/json"
                                :body (-> transaction
                                          fmt/edn->json
                                          (assoc :description "Got me a pocket full of change")))
          :expected #:transaction{:description "Got me a pocket full of change"
                                  :transaction-date (t/local-date 2016 2 1)
                                  :memo "Pre-existing transaction"}
          :expected-response {:description "Got me a pocket full of change"
                              :transactionDate "2016-02-01"
                              :memo "Pre-existing transaction"
                              :_type "transaction"})))))

(deftest a-user-cannot-update-a-transaction-in-anothers-entity
  (with-context existing-context
    (assert-blocked-update (update-a-transaction "jane@doe.com"))))

(def ^:private ingested-context
  (conj context
        #:transaction{:description "Kroger"
                      :entity "Personal"
                      :transaction-date (t/local-date 2016 2 2)
                      :quantity 10M
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :source :ingestion
                      :review-status :pending}))

(defn- review-a-transaction
  [email body]
  (let [transaction (find-transaction [(t/local-date 2016 2 2) "Kroger"])
        response (-> (request :patch (path :api
                                           :transactions
                                           (:id transaction))
                              :user (find-user email)
                              :body (merge transaction body))
                     app
                     parse-body)]
    [response (entities/find transaction)]))

(deftest a-user-can-accept-an-ingested-transaction-in-his-entity
  (with-context ingested-context
    (let [[response retrieved] (review-a-transaction
                                 "john@doe.com"
                                 {:transaction/review-status :accepted})]
      (is (http-success? response))
      (is (comparable? #:transaction{:source :ingestion
                                     :review-status :accepted}
                       retrieved)
          "The review status is updated and the source is kept"))))

(deftest a-user-cannot-accept-an-ingested-transaction-in-anothers-entity
  (with-context ingested-context
    (let [[response retrieved] (review-a-transaction
                                 "jane@doe.com"
                                 {:transaction/review-status :accepted})]
      (is (http-not-found? response))
      (is (comparable? #:transaction{:review-status :pending}
                       retrieved)
          "The review status is not updated"))))

(deftest a-user-cannot-change-the-source-of-a-transaction
  (with-context ingested-context
    (let [[_ retrieved] (review-a-transaction
                          "john@doe.com"
                          {:transaction/source :user})]
      (is (comparable? #:transaction{:source :ingestion
                                     :review-status :pending}
                       retrieved)
          "The source is not changed"))))

(defn- delete-a-transaction
  [email]
  (with-context existing-context
    (let [transaction (find-transaction [(t/local-date 2016 2 1) "Paycheck"])
          response (-> (request :delete (path :api
                                             :transactions
                                             (:id transaction))
                                :user (find-user email))
                       app)]
      [response (entities/find transaction)])))

(defn- assert-successful-delete
  [[response retrieved]]
  (is (http-success? response))
  (is (nil? retrieved)
      "The record cannot be retrieved after delete"))

(defn- assert-blocked-delete
  [[response retrieved]]
  (is (http-not-found? response))
  (is retrieved
      "The record can be retrieved after a blocked delete"))

(deftest a-user-can-delete-a-transaction-in-his-entity
  (assert-successful-delete (delete-a-transaction "john@doe.com")))

(deftest a-user-cannot-delete-a-transaction-in-anothers-entity
  (assert-blocked-delete (delete-a-transaction "jane@doe.com")))

(def ^:private reconciled-context
  (conj existing-context
        #:reconciliation{:account "Checking"
                         :end-of-period (t/local-date 2016 2 1)
                         :balance 1000M
                         :status :completed
                         :items [[(t/local-date 2016 2 1) 1000M]]}))

(deftest a-transaction-in-a-completed-reconciliation-cannot-be-deleted
  (with-context reconciled-context
    (let [transaction (find-transaction [(t/local-date 2016 2 1) "Paycheck"])
          response (-> (request :delete (path :api
                                             :transactions
                                             (:id transaction))
                                :user (find-user "john@doe.com"))
                       app
                       parse-body)]
      (is (http-bad-request? response))
      (is (= {:message "Cannot delete transaction with reconciled items"}
             (:parsed-body response))
          "The reason is given")
      (is (entities/find transaction)
          "The transaction can still be retrieved"))))

(def ^:private purchase-context
  (conj context
        #:commodity{:name "Apple, Inc."
                    :entity "Personal"
                    :symbol "AAPL"
                    :type :stock
                    :exchange :nasdaq}
        #:account{:name "IRA"
                  :entity "Personal"
                  :type :asset}
        #:transaction{:transaction-date (t/local-date 2016 1 1)
                      :entity "Personal"
                      :description "Opening balance"
                      :debit-account "IRA"
                      :credit-account "Salary"
                      :quantity 2000M}
        #:trade{:type :purchase
                :entity "Personal"
                :account "IRA"
                :commodity "AAPL"
                :date (t/local-date 2016 1 2)
                :shares 100M
                :value 1000M}))

(def ^:private sale-context
  (conj purchase-context
        #:trade{:type :sale
                :entity "Personal"
                :account "IRA"
                :commodity "AAPL"
                :inventory-method :fifo
                :date (t/local-date 2016 3 2)
                :shares 25M
                :value 375M}))

(defn- delete-a-trade-transaction
  [ctx date-and-desc]
  (with-context ctx
    (let [transaction (find-transaction date-and-desc)
          ira (find-account "IRA")
          response (-> (request :delete (path :api
                                             :transactions
                                             (:id transaction))
                                :user (find-user "john@doe.com"))
                       app)]
      {:response response
       :transaction (entities/find transaction)
       :ira (entities/find ira)
       :lot (first (lots/select {:lot/account ira}))})))

(deftest a-user-can-delete-a-purchase-transaction-and-undo-the-trade
  (let [{:keys [response transaction ira lot]}
        (delete-a-trade-transaction purchase-context
                                    [(t/local-date 2016 1 2)
                                     #"^Purchase 100\.000 shares of AAPL"])]
    (is (http-success? response))
    (is (nil? transaction)
        "The transaction cannot be retrieved after delete")
    (is (comparable? {:account/quantity 2000M} ira)
        "The account balance is restored to before the purchase")
    (is (nil? lot)
        "The lot is removed")))

(deftest a-user-can-delete-a-sale-transaction-and-undo-the-trade
  (let [{:keys [response transaction ira lot]}
        (delete-a-trade-transaction sale-context
                                    [(t/local-date 2016 3 2)
                                     #"^Sell 25\.000 shares of AAPL"])]
    (is (http-success? response))
    (is (nil? transaction)
        "The transaction cannot be retrieved after delete")
    (is (comparable? {:account/quantity 1000M} ira)
        "The account balance is restored to before the sale")
    (is (comparable? {:lot/shares-owned 100M} lot)
        "The shares are restored to the lot")))

(deftest a-user-cannot-delete-a-purchase-transaction-after-shares-are-sold
  (let [{:keys [response transaction]}
        (delete-a-trade-transaction sale-context
                                    [(t/local-date 2016 1 2)
                                     #"^Purchase 100\.000 shares of AAPL"])]
    (is (not (<= 200 (:status response) 299))
        "The delete is blocked because shares have already been sold from the lot")
    (is transaction
        "The transaction can still be retrieved after a blocked delete")))
