(ns clj-money.api.scheduled-transactions-test
  (:require [clojure.test :refer [use-fixtures deftest is testing]]
            [clojure.pprint :refer [pprint]]
            [ring.mock.request :as req]
            [java-time.api :as t]
            [dgknght.app-lib.web :refer [path]]
            [dgknght.app-lib.test-assertions]
            [clj-money.util :as util]
            [clj-money.entities :as entities]
            [clj-money.dates :as dates :refer [with-fixed-time]]
            [clj-money.api.test-helper :refer [add-auth
                                               parse-body
                                               request
                                               jsonize-decimals]]
            [clj-money.factories.user-factory]
            [clj-money.test-context :refer [with-context
                                            basic-context
                                            find-user
                                            find-entity
                                            find-account
                                            find-scheduled-transaction]]
            [clj-money.test-helpers :refer [reset-db
                                            parse-edn-body]]
            [clj-money.web.test-handler :refer [app]]))

(use-fixtures :each reset-db)

(def ^:private sched-trans-context
  (conj basic-context
        #:scheduled-transaction{:entity "Personal"
                                :last-occurrence (t/local-date 2015 3 2)
                                :start-date (t/local-date 2004 3 2)
                                :enabled true
                                :date-spec {:day 2
                                            :month 3}
                                :period [1 :year]
                                :description "Landlord"
                                :memo "automatically created"
                                :items [#:scheduled-transaction-item{:action :credit
                                                                     :account "Checking"
                                                                     :quantity 50M
                                                                     :memo "checking"}
                                        #:scheduled-transaction-item{:action :debit
                                                                     :account "Rent"
                                                                     :quantity 50M
                                                                     :memo "rent"}]}))

(defn- get-list
  [user-email & {:keys [content-type]
                 :or {content-type "application/edn"}}]
  (let [entity (find-entity "Personal")]
    (-> (request :get (path :api
                            :entities
                            (:id entity)
                            :scheduled-transactions)
                 :content-type content-type
                 :user (find-user user-email))
        app
        parse-body)))

(defn- assert-successful-list
  [{:as response :keys [parsed-body]}
   & {:keys [expected]
      :or {expected [#:scheduled-transaction{:start-date (t/local-date 2004 03 02)
                                             :description "Landlord"
                                             :memo "automatically created"
                                             :period [1 :year]
                                             :items [#:scheduled-transaction-item{:action :credit
                                                                                  :quantity 50M
                                                                                  :memo "checking"}
                                                     #:scheduled-transaction-item{:action :debit
                                                                                  :quantity 50M
                                                                                  :memo "rent"}]}]}}]
  (is (http-success? response))
  (is (seq-of-maps-like? expected (jsonize-decimals parsed-body))
        "The body contains the existing scheduled transactions"))

(defn- assert-blocked-list
  [{:as response :keys [edn-body parsed-body]}]
  (is (http-success? response))
  (let [body (or parsed-body edn-body)]
    (is (empty? body))))

(deftest a-user-can-get-a-list-of-scheduled-transactions-in-his-entity
  (with-context sched-trans-context
    (testing "default format (edn)"
      (assert-successful-list (get-list "john@doe.com")))
    (testing "json format"
      (assert-successful-list
        (get-list "john@doe.com" :content-type "application/json")
        :expected [{:description "Landlord"
                    :startDate "2004-03-02"
                    :period [1 "year"]
                    :items [{:action "credit"
                             :quantity "50.00"
                             :memo "checking"
                             :_type "scheduled-transaction-item"}
                            {:action "debit"
                             :quantity "50.00"
                             :memo "rent"
                             :_type "scheduled-transaction-item"}]
                    :_type "scheduled-transaction"}]))))

(deftest a-user-cannot-get-a-list-of-scheduled-transactions-for-anothers-entity
  (with-context sched-trans-context
    (assert-blocked-list (get-list "jane@doe.com"))))

(defn- attr []
  #:scheduled-transaction{:description "Paycheck"
                          :start-date (t/local-date 2021 01 01)
                          :date-spec {:days #{:friday}}
                          :period [2 :week]
                          :memo "biweekly"
                          :items [#:scheduled-transaction-item{:action :debit
                                                               :quantity 1000M
                                                               :account (util/->entity-ref (find-account "Checking"))
                                                               :memo "checking"}
                                  #:scheduled-transaction-item{:action :credit
                                                               :quantity 1000M
                                                               :account (util/->entity-ref (find-account "Salary"))
                                                               :memo "salary"}]})

(defn- create-sched-tran
  [user-email & {:keys [content-type body]
                 :or {content-type "application/edn"}}]
  (let [entity (find-entity "Personal")
        default-body (attr)
        request-body (or body default-body)
        response (-> (request :post (path :api
                                          :entities
                                          (:id entity)
                                          :scheduled-transactions)
                              :content-type content-type
                              :body request-body
                              :user (find-user user-email))
                     app
                     parse-body)]
    [response
     (-> response
         :parsed-body
         :id
         entities/find)]))

(defn- assert-sched-tran-created
  [[{:as response :keys [parsed-body]} retrieved]
   & {:keys [expected
             expected-response]
      :or {expected #:scheduled-transaction{:description "Paycheck"
                                            :start-date (t/local-date 2021 1 1)
                                            :date-spec {:days #{:friday}}
                                            :period [2 :week]
                                            :memo "biweekly"
                                            :items [#:scheduled-transaction-item{:action :debit
                                                                                 :quantity 1000M
                                                                                 :memo "checking"}
                                                    #:scheduled-transaction-item{:action :credit
                                                                                 :quantity 1000M
                                                                                 :memo "salary"}]}}}]
  (is (http-created? response))
  (is (:id parsed-body) "The return value contains an :id")
  (is (comparable? (or expected-response
                       expected)
                   parsed-body)
      "The return value contains the created schedule transaction")
  (is (comparable? expected retrieved)
      "The scheduled transaction can be retrieved"))

(defn- assert-blocked-create
  [[response retrieved]]
  (is (http-not-found? response))
  (is (empty? retrieved) "The record is not created"))

(deftest a-user-can-create-a-scheduled-transaction-in-his-entity
  (with-context sched-trans-context
    (testing "default format (edn)"
        (assert-sched-tran-created (create-sched-tran "john@doe.com")))
    (testing "json format"
      (assert-sched-tran-created
        (create-sched-tran "john@doe.com"
                           :content-type "application/json"
                           :body {:description "Rent"
                                  :startDate "2020-01-01"
                                  :dateSpec {:days ["friday"]}
                                  :period [2 "week"]
                                  :memo "biweekly"
                                  :_type "scheduled-transaction"
                                  :items [{:action "debit"
                                           :account (util/->entity-ref (find-account "Rent"))
                                           :quantity 1000
                                           :memo "rent"
                                           :_type "scheduled-transaction-item"}
                                          {:action "credit"
                                           :account (util/->entity-ref (find-account "Checking"))
                                           :quantity 1000
                                           :memo "checking"
                                           :_type "scheduled-transaction-item"}]})
        :expected #:scheduled-transaction{:description "Rent"
                                          :start-date (t/local-date 2020 1 1)
                                          :date-spec {:days #{:friday}}
                                          :period [2 :week]
                                          :memo "biweekly"
                                          :items [#:scheduled-transaction-item{:action :debit
                                                                               :quantity 1000M
                                                                               :memo "rent"}
                                                  #:scheduled-transaction-item{:action :credit
                                                                               :quantity 1000M
                                                                               :memo "checking"}]}
        :expected-response {:description "Rent"
                            :startDate "2020-01-01"
                            :dateSpec {:days ["friday"]}
                            :period [2 "week"]
                            :memo "biweekly"
                            :_type "scheduled-transaction"
                            :items [{:action "debit"
                                     :quantity 1000
                                     :memo "rent"
                                     :_type "scheduled-transaction-item"}
                                    {:action "credit"
                                     :quantity 1000
                                     :memo "checking"
                                     :_type "scheduled-transaction-item"}]}))))

(deftest a-user-cannot-create-a-scheduled-transaction-in-anothers-entity
  (with-context sched-trans-context
    (assert-blocked-create (create-sched-tran "jane@doe.com"))))

(def ^:private update-context
  (conj basic-context
        #:scheduled-transaction{:entity "Personal"
                                :description "Paycheck"
                                :enabled true
                                :period [1 :month]
                                :last-occurrence (t/local-date 2016 1 1)
                                :start-date (t/local-date 2015 1 1)
                                :date-spec {:day 1}
                                :items [#:scheduled-transaction-item{:action :debit
                                                                     :account "Checking"
                                                                     :quantity 1000M}
                                        #:scheduled-transaction-item{:action :credit
                                                                     :account "Salary"
                                                                     :quantity 1000M}]}))

(defn- update-sched-tran
  [user-email & {:keys [content-type body]
                 :or {content-type "application/edn"
                      body #:scheduled-transaction{:period [2 :week]}}}]
  (let [tran (find-scheduled-transaction "Paycheck")]
    [(-> (request :patch (path :api
                               :scheduled-transactions
                               (:id tran))
                  :content-type content-type
                  :body body
                  :user (find-user user-email))
         app
         parse-body)
     (entities/find tran)]))

(defn- assert-successful-update
  [[{:keys [parsed-body] :as response} retrieved]
   & {:keys [expected expected-response]
    :or {expected #:scheduled-transaction{:period [2 :week]}}}]
  (is (http-success? response))
  (is (comparable? (or expected-response expected)
                   parsed-body)
      "The updated scheduled transaction is returned")
  (is (comparable? expected retrieved)
      "The database is updated correctly"))

(defn- assert-blocked-update
  [[response retrieved]]
  (is (http-not-found? response))
  (is (comparable? #:scheduled-transaction{:period [1 :month]}
         retrieved)
      "The database is not updated"))

(deftest a-user-can-edit-a-scheduled-transaction-in-his-entity
  (with-context update-context
    (testing "default format (edn)"
      (assert-successful-update (update-sched-tran "john@doe.com")))
    (testing "json format"
      (assert-successful-update
        (update-sched-tran "john@doe.com"
                           :content-type "application/json"
                           :body {:period [5 :month]
                                  :_type "scheduled-transaction"})
        :expected #:scheduled-transaction{:period [5 :month]}
        :expected-response {:period [5 "month"]
                            :_type "scheduled-transaction"}))))

(deftest a-user-cannot-edit-a-scheduled-transaction-in-anothers-entity
  (with-context update-context
    (assert-blocked-update (update-sched-tran "jane@doe.com"))))

(defn- delete-sched-tran
  [user-email]
  (with-context update-context
    (let [tran (find-scheduled-transaction "Paycheck")]
      [(-> (req/request :delete (path :api
                                      :scheduled-transactions
                                      (:id tran)))
           (add-auth (find-user user-email))
           app
           parse-edn-body)
       (entities/find tran)])))

(defn- assert-successful-delete
  [[response retrieved]]
  (is (http-no-content? response))
  (is (nil? retrieved) "The record cannot be retrieved after delete"))

(defn- assert-blocked-delete
  [[response retrieved]]
  (is (http-not-found? response))
  (is retrieved "The record can still be retrieved after blocked delete"))

(deftest a-user-can-delete-a-scheduled-transaction-in-his-entity
  (assert-successful-delete (delete-sched-tran "john@doe.com")))

(deftest a-user-cannot-delete-a-scheduled-transaction-in-anothers-entity
  (assert-blocked-delete (delete-sched-tran "jane@doe.com")))

(def ^:private realize-context
  (conj update-context
        #:transaction{:entity "Personal"
                      :description "Existing Payment"
                      :transaction-date (t/local-date 2016 1 15)
                      :quantity 50M
                      :debit-account "Rent"
                      :credit-account "Checking"}))

(defn- realize-trans
  [user-email]
  (let [sched-tran (find-scheduled-transaction "Paycheck")]
    (with-fixed-time "2016-02-02T00:00:00Z"
      (-> (req/request :post (path :api
                                   :scheduled-transactions
                                   (:id sched-tran)
                                   :realize))
          (add-auth (find-user user-email))
          app
          parse-body))))

(defn- assert-successful-realization
  [{:as response :keys [parsed-body]}]
  (is (http-created? response))
  (is (seq-of-maps-like?
        [#:transaction{:description "Paycheck"
                       :transaction-date (t/local-date 2016 2 1)
                       :items [#:transaction-item{:quantity 1000M
                                                  :action :debit}
                               #:transaction-item{:quantity 1000M
                                                  :action :credit}]}]
        parsed-body)
      "Only the newly created transaction is returned, not pre-existing ones")
  (is (seq-of-maps-like?
        [#:transaction{:description "Paycheck"
                       :transaction-date (t/local-date 2016 2 1)
                       :items [#:transaction-item{:quantity 1000M
                                                  :action :debit}
                               #:transaction-item{:quantity 1000M
                                                  :action :credit}]}]
        (entities/select #:transaction{:description "Paycheck"}))
      "The transaction is created with the next projected transaction date")
  (is (comparable? #:scheduled-transaction{:last-occurrence (t/local-date 2016 2 1)}
                   (entities/find (find-scheduled-transaction "Paycheck")))
      "The scheduled trx record is updated with the last occurrence")
  (is (= [#:transaction-item{:index 0 :quantity 50M :balance -50M}
          #:transaction-item{:index 1 :quantity 1000M :balance 950M}]
         (->> (entities/select {:transaction-item/account (find-account "Checking")}
                               :sort [:transaction-item/index])
              (map #(select-keys % [:transaction-item/index
                                    :transaction-item/quantity
                                    :transaction-item/balance]))))
      "The pre-existing item keeps its index/balance and the new item is appended without reprocessing account history"))

(defn- assert-blocked-realization
  [response]
  (is (http-not-found? response))
  (is (empty? (entities/select #:transaction{:description "Paycheck"}))
      "The transaction is not created.")
  (is (comparable? #:scheduled-transaction{:last-occurrence (t/local-date 2016 1 1)}
                   (entities/find (find-scheduled-transaction "Paycheck")))
      "The scheduled trx record is not updated with the last occurrence"))

(deftest a-user-can-realize-a-scheduled-transaction-in-his-entity
  (with-context realize-context
    (assert-successful-realization (realize-trans "john@doe.com"))))

(deftest a-user-cannot-realize-a-scheduled-transaction-in-anothers-entity
  (with-context update-context
    (assert-blocked-realization (realize-trans "jane@doe.com"))))

(def ^:private mass-realize-context
  (conj update-context
        #:scheduled-transaction{:entity "Personal"
                                :description "Groceries"
                                :period [1 :week]
                                :last-occurrence (t/local-date 2016 1 24)
                                :start-date (t/local-date 2015 1 1)
                                :enabled true
                                :date-spec {:days #{:sunday} }
                                :items [#:scheduled-transaction-item{:action :debit
                                                                     :account "Groceries"
                                                                     :quantity 100M}
                                        #:scheduled-transaction-item{:action :credit
                                                                     :account "Checking"
                                                                     :quantity 100M}]}
        #:scheduled-transaction{:entity "Personal"
                                :description "Groceries disabled"
                                :period [1 :week]
                                :last-occurrence (t/local-date 2016 1 24)
                                :start-date (t/local-date 2015 1 1)
                                :enabled false
                                :date-spec {:days #{:sunday} }
                                :items [#:scheduled-transaction-item{:action :debit
                                                                     :account "Groceries"
                                                                     :quantity 100M}
                                        #:scheduled-transaction-item{:action :credit
                                                                     :account "Checking"
                                                                     :quantity 100M}]}
        #:scheduled-transaction{:entity "Personal"
                                :description "Groceries after end date"
                                :period [1 :week]
                                :last-occurrence (t/local-date 2016 1 24)
                                :start-date (t/local-date 2015 1 1)
                                :end-date (t/local-date 2015 12 31)
                                :enabled true
                                :date-spec {:days #{:sunday} }
                                :items [#:scheduled-transaction-item{:action :debit
                                                                     :account "Groceries"
                                                                     :quantity 100M}
                                        #:scheduled-transaction-item{:action :credit
                                                                     :account "Checking"
                                                                     :quantity 100M}]}))

(defn- realize-all-trans
  [user-email]
  (let [entity (find-entity "Personal")]
    (with-fixed-time "2016-02-02T00:00:00Z"
      (-> (req/request :post (path :api
                                   :entities
                                   (:id entity)
                                   :scheduled-transactions
                                   :realize))
          (add-auth (find-user user-email))
          app
          parse-body))))

(defn- assert-successful-mass-realization
  [{:as response :keys [parsed-body]}]
  (is (http-created? response))
  (let [expected [#:transaction{:description "Groceries"
                                :transaction-date (t/local-date 2016 1 31)}
                  #:transaction{:description "Paycheck"
                                :transaction-date (t/local-date 2016 2 1)}
                  #:transaction{:description "Groceries"
                                :transaction-date (t/local-date 2016 2 7)}]]
    (is (seq-of-maps-like? expected parsed-body)
        "The created transactions are returned.")
    (is (seq-of-maps-like? expected
                           (entities/select
                             {:transaction/entity (find-entity "Personal")}
                             :sort [:transaction/transaction-date]))
        "The transactions can be retrieved.")))

(defn- assert-blocked-mass-realization
  [response]
  (is (http-not-found? response))
  (is (empty? (entities/select
                {:transaction/entity (find-entity "Personal")}
                :sort [:transaction/transaction-date]))
      "No transactions are created."))

(deftest a-user-can-realize-all-scheduled-transactions-in-his-entity
  (with-context mass-realize-context
    (assert-successful-mass-realization
      (realize-all-trans "john@doe.com"))))

(deftest a-user-cannot-realize-all-transactions-in-anothers-entity
  (with-context mass-realize-context
    (assert-blocked-mass-realization
      (realize-all-trans "jane@doe.com"))))

; Realizes one scheduled transaction, or all of them if no description is given,
; with the specified JSON body, on 2016-02-02
(defn- realize-with-body
  [body & {:keys [description]}]
  (let [url (if description
              (path :api
                    :scheduled-transactions
                    (:id (find-scheduled-transaction description))
                    :realize)
              (path :api
                    :entities
                    (:id (find-entity "Personal"))
                    :scheduled-transactions
                    :realize))]
    (with-fixed-time "2016-02-02T00:00:00Z"
      (-> (request :post url
                   :content-type "application/json"
                   :body body
                   :user (find-user "john@doe.com"))
          app
          parse-body))))

(defn- realized
  []
  (->> (entities/select {:transaction/entity (find-entity "Personal")})
       (map (juxt :transaction/description :transaction/transaction-date))
       set))

(deftest a-user-can-realize-a-scheduled-transaction-through-a-date
  (with-context update-context
    (is (http-created? (realize-with-body {:through "2016-03-01"}
                                          :description "Paycheck")))
    (is (= #{["Paycheck" (t/local-date 2016 2 1)]
             ["Paycheck" (t/local-date 2016 3 1)]}
           (realized))
        "Occurrences on or before the through date are created")
    (is (comparable? #:scheduled-transaction{:last-occurrence (t/local-date 2016 3 1)}
                     (entities/find (find-scheduled-transaction "Paycheck"))))))

(def ^:private weekly-items
  [#:scheduled-transaction-item{:action :debit
                                :account "Groceries"
                                :quantity 100M}
   #:scheduled-transaction-item{:action :credit
                                :account "Checking"
                                :quantity 100M}])

(def ^:private through-context
  (conj mass-realize-context
        #:scheduled-transaction{:entity "Personal"
                                :description "Starts later"
                                :period [1 :week]
                                :start-date (t/local-date 2016 2 8)
                                :enabled true
                                :date-spec {:days #{:wednesday}}
                                :items weekly-items}
        #:scheduled-transaction{:entity "Personal"
                                :description "Recently ended"
                                :period [1 :week]
                                :last-occurrence (t/local-date 2016 1 20)
                                :start-date (t/local-date 2015 1 1)
                                :end-date (t/local-date 2016 1 31)
                                :enabled true
                                :date-spec {:days #{:wednesday}}
                                :items weekly-items}))

(deftest a-user-can-realize-all-scheduled-transactions-through-today
  (with-context through-context
    (is (http-created? (realize-with-body {:through "2016-02-02"})))
    (is (= #{["Groceries" (t/local-date 2016 1 31)]
             ["Paycheck" (t/local-date 2016 2 1)]
             ["Recently ended" (t/local-date 2016 1 27)]}
           (realized))
        "Later occurrences are omitted and those missed before an end date are included")))

(deftest a-user-can-realize-all-scheduled-transactions-through-a-future-date
  (with-context through-context
    (is (http-created? (realize-with-body {:through "2016-02-10"})))
    (is (= #{["Groceries" (t/local-date 2016 1 31)]
             ["Groceries" (t/local-date 2016 2 7)]
             ["Paycheck" (t/local-date 2016 2 1)]
             ["Recently ended" (t/local-date 2016 1 27)]
             ["Starts later" (t/local-date 2016 2 10)]}
           (realized))
        "Schedules that start on or before the through date are included")))

(deftest scheduled-transactions-are-not-realized-through-an-invalid-date
  (with-context mass-realize-context
    (doseq [through ["tomorrow" "2016-02-30" "" 20160202 nil]
            description [nil "Paycheck"]]
      (testing (str (pr-str through) " for " (or description "all"))
        (is (http-bad-request? (realize-with-body {:through through}
                                                  :description description)))))
    (is (empty? (realized)) "No transactions are created")))

; Extends mass-realize-context with a transaction whose next occurrence
; is more than 7 days away at the fixed test time, so it is active but
; not pending.
(def ^:private count-context
  (conj mass-realize-context
        #:scheduled-transaction{:entity "Personal"
                                :description "Far Future"
                                :period [1 :month]
                                :last-occurrence (t/local-date 2016 1 28)
                                :start-date (t/local-date 2015 1 1)
                                :enabled true
                                :date-spec {:day 28}
                                :items [#:scheduled-transaction-item{:action :debit
                                                                     :account "Checking"
                                                                     :quantity 200M}
                                        #:scheduled-transaction-item{:action :credit
                                                                     :account "Salary"
                                                                     :quantity 200M}]}))

(defn- get-count
  [user-email & {:keys [pending?]}]
  (let [entity (find-entity "Personal")
        url (cond-> (path :api
                          :entities
                          (:id entity)
                          :scheduled-transactions
                          :count)
              pending? (str "?pending=true"))]
    (with-fixed-time "2016-02-02T00:00:00Z"
      (-> (request :get url
                   :user (find-user user-email))
          app
          parse-body))))

(defn- assert-successful-count
  [{:as response :keys [parsed-body]} expected]
  (is (http-success? response))
  (is (= {:count expected} parsed-body)
      (str "The response contains the expected count of " expected)))

(defn- assert-blocked-count
  [response]
  (is (http-not-found? response)))

(deftest a-user-can-get-a-count-of-pending-scheduled-transactions
  (with-context count-context
    (testing "pending transactions only"
      ; Paycheck (next 2016-02-01) and Groceries (next 2016-01-31) are within
      ; 7 days; Far Future (next 2016-02-28) is excluded by the pending filter
      (assert-successful-count (get-count "john@doe.com" :pending? true) 2))
    (testing "all active transactions (no pending filter)"
      ; Far Future is active (enabled, started, not ended) so it is included
      (assert-successful-count (get-count "john@doe.com") 3))))

(deftest a-user-cannot-get-a-count-of-pending-scheduled-transactions-for-anothers-entity
  (with-context count-context
    (assert-blocked-count (get-count "jane@doe.com" :pending? true))))
