(ns clj-money.entities.transactions-test
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.pprint :refer [pprint]]
            [java-time.api :as t]
            [clj-money.db.ref]
            [clj-factory.core :refer [factory]]
            [dgknght.app-lib.test_assertions]
            [dgknght.app-lib.validation :as v]
            [clj-money.config :refer [env]]
            [clj-money.util :as util]
            [clj-money.entity-helpers :as helpers :refer [assert-deleted]]
            [clj-money.db :as db]
            [clj-money.entities :as entities]
            [clj-money.entities.ref]
            [clj-money.entities.transactions :as transactions]
            [clj-money.entities.propagation :as prop]
            [clj-money.factories.user-factory]
            [clj-money.factories.entity-factory]
            [clj-money.test-context :refer [with-context
                                            find-entity
                                            find-account
                                            find-accounts
                                            find-transaction
                                            find-reconciliation]]
            [clj-money.test-helpers :refer [dbtest
                                              put-and-propagate
                                              delete-and-propagate
                                              await-propagation
                                              with-propagation*]]
            [clj-money.spies :as spy])
  (:import clojure.lang.ExceptionInfo))

(def ^:private reload-account
  (comp entities/find
        find-account))

(defn- assert-account-quantities
  [& {:as balances}]
  (doseq [[account balance] balances]
    (is (= balance (:account/quantity (entities/find account)))
        (format "%s should have the quantity %s"
                (:account/name account)
                balance))))

(defmulti items-by-account type)

(defmethod items-by-account clojure.lang.PersistentVector
  [accounts]
  (map items-by-account accounts))

(defmethod items-by-account java.lang.String
  [account-name]
  (items-by-account (find-account account-name)))

(defmethod items-by-account :default
  [account]
  (map #(select-keys % [:transaction-item/index
                        :transaction-item/quantity
                        :transaction-item/balance])
       (entities/select {:transaction-item/account account}
                        :sort [:transaction-item/index])))

(def base-context
  [(factory :user, {:user/email "john@doe.com"})
   #:entity{:name "Personal"
            :user "john@doe.com"}
   #:commodity{:name "US Dollar"
               :entity "Personal"
               :symbol "USD"
               :type :currency}
   #:account{:name "Checking"
             :type :asset
             :entity "Personal"}
   #:account{:name "Salary"
             :type :income
             :entity "Personal"}
   #:account{:name "Groceries"
             :type :expense
             :entity "Personal"}])

; This is the canonical structure
(defn attributes []
  #:transaction{:transaction-date (t/local-date 2016 3 2)
                :description "Paycheck"
                :memo "final, partial"
                :entity (find-entity "Personal")
                :items [#:transaction-item{:action :debit
                                           :account (find-account "Checking")
                                           :quantity 1000M}
                        #:transaction-item{:action :credit
                                           :account (find-account "Salary")
                                           :quantity 1000M
                                           :memo "conf # 123"}]})

(defn- assert-created
  [attr]
  (helpers/assert-created attr
                          :refs [:transaction/entity
                                 :transaction-item/account]
                          :compare-result? false
                          :ignore-nils? true))

(defn- assert-invalid
  [attr errors]
  (helpers/assert-invalid attr errors :put-opts {:spec :bilateral}))

(dbtest create-a-transaction
  (with-context base-context
    (assert-created (attributes))))

(dbtest create-and-propagate-a-transaction
        (with-context base-context
          (let [date (t/local-date 2016 3 2)]
            (put-and-propagate (attributes))
            (testing "entity updates"
              (is (comparable? #:entity{:transaction-date-range [date date]}
                               (entities/find (find-entity "Personal")))
                  "The entity is updated with the transaction dates"))
            (testing "account updates"
              (is (comparable? #:account{:transaction-date-range [date date]}
                               (reload-account "Checking"))
                  "The debited account is updated with transaction dates")
              (is (comparable? #:account{:transaction-date-range [date date]}
                               (reload-account "Salary"))
                  "The credited account is updated with transaction dates"))
            (testing "item updates"
              (is (seq-of-maps-like? [#:transaction-item{:index 0
                                                         :balance 1000M}
                                      #:transaction-item{:index 0
                                                         :balance 1000M}]
                                     (entities/select
                                       {:transaction/transaction-date date}
                                       :entity-type :transaction-item))
                  "The item indices and balances are calculated")))))

(dbtest create-an-ingested-transaction
  (with-context base-context
    (assert-created (assoc (attributes)
                           :transaction/source :ingestion
                           :transaction/review-status :pending))))

(dbtest an-ingested-transaction-requires-a-review-status
  (with-context base-context
    (assert-invalid (assoc (attributes) :transaction/source :ingestion)
                    {:transaction/review-status ["An ingested transaction must have a review status, and only an ingested or imported transaction can be pending review"]})))

(dbtest a-user-transaction-cannot-be-pending-review
  (with-context base-context
    (assert-invalid (assoc (attributes) :transaction/review-status :pending)
                    {:transaction/review-status ["An ingested transaction must have a review status, and only an ingested or imported transaction can be pending review"]})))

(dbtest a-user-transaction-can-be-accepted
  (with-context base-context
    (assert-created (assoc (attributes) :transaction/review-status :accepted))))

(dbtest transaction-date-is-required
  (with-context base-context
    (assert-invalid (dissoc (attributes)
                            :transaction/transaction-date)
                    {:transaction/transaction-date ["Transaction date is required"]})))

(dbtest entity-is-required
  (with-context base-context
    (assert-invalid (dissoc (attributes)
                            :transaction/entity)
                    {:transaction/entity ["Entity is required"]})))

(dbtest items-must-be-specified
  (with-context base-context
    (assert-invalid (dissoc (attributes) :transaction/items)
                    {:transaction/items ["A new transaction must have items"]})))

(dbtest items-cannot-be-nil
  (with-context base-context
    (assert-invalid (assoc (attributes) :transaction/items nil)
                    {:transaction/items ["Items must be a list of values"]})))

(dbtest items-cannot-be-empty
  (with-context base-context
    (assert-invalid (assoc (attributes) :transaction/items [])
                    {:transaction/items ["Items must contain at least 1 item(s)"]})))

(dbtest item-quantity-is-required
  (with-context base-context
    (try
      (-> (attributes)
          (update-in [:transaction/items 0]
                     dissoc
                     :transaction-item/quantity)
          entities/put)
      (is false "Expected an exception, but none was thrown")
      (catch ExceptionInfo e
        (is (seq-containing-value?
              "Quantity is required"
              (get-in (ex-data e)
                       [::v/errors
                        :transaction/items
                        0
                        :transaction-item/quantity])))))))

(dbtest item-quantity-must-be-greater-than-zero
  (with-context base-context
    (try
      (-> (attributes)
          (assoc-in [:transaction/items
                     0
                     :transaction-item/quantity]
                    -1000M)
          entities/put)
      (is false "Expected an exception, but none was thrown")
      (catch ExceptionInfo e
        (is (seq-containing-value?
              "Quantity must be a positive number"
              (get-in (ex-data e)
                      [::v/errors
                       :transaction/items
                       0
                       :transaction-item/quantity])))))))

(def insert-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2016 3 2)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2016 3 10)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 100M}))

(dbtest insert-transaction-before-the-end
  (with-context insert-context
    (put-and-propagate
      #:transaction{:transaction-date (t/local-date 2016 3 3)
                    :entity (find-entity "Personal")
                    :description "Kroger"
                    :debit-account (find-account "Groceries")
                    :credit-account (find-account "Checking")
                    :quantity 99M})
    (is (= [#:transaction-item{:index 0
                               :quantity 1000M
                               :balance 1000M}
            #:transaction-item{:index 1
                               :quantity 99M
                               :balance 901M}
            #:transaction-item{:index 2
                               :quantity 100M
                               :balance 801M}]
           (items-by-account "Checking"))
        "The checking item indexes and balances are adjusted")
    (is (= 801M (:account/quantity (reload-account "Checking")))
        "The checking account quantity is updated")
    (is (= 199M (:account/quantity (reload-account "Groceries")))
        "The groceries account quantity is updated")))

(def multi-context
  (conj base-context
        #:account{:name "Bonus"
                  :type :income
                  :entity "Personal"
                  :commodity "USD"}))

(dbtest create-a-transaction-with-multiple-items-for-one-account
  (with-context multi-context
    (put-and-propagate
      #:transaction{:transaction-date (t/local-date 2016 3 2)
                    :entity (find-entity "Personal")
                    :description "Paycheck"
                    :items [#:transaction-item{:action :debit
                                               :account (find-account "Checking")
                                               :quantity 1000M}
                            #:transaction-item{:action :debit
                                               :account (find-account "Checking")
                                               :quantity 100M}
                            #:transaction-item{:action :credit
                                               :account (find-account "Salary")
                                               :quantity 1000M}
                            #:transaction-item{:action :credit
                                               :account (find-account "Bonus")
                                               :quantity 100M}]})
    (is (comparable? {:account/transaction-date-range [(t/local-date 2016 3 2)
                                                       (t/local-date 2016 3 2)]}
                     (reload-account "Checking"))
        "The checking account transaction date boundaries reflect all transactions")
    (is (= [{:transaction-item/index 0
             :transaction-item/quantity 1000M
             :transaction-item/balance 1000M}
            {:transaction-item/index 1
             :transaction-item/quantity 100M
             :transaction-item/balance 1100M}]
           (items-by-account "Checking"))
        "The checking account items has sequential indices and a running balance")))

(def delete-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2016 3 2)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2016 3 3)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 100M}
        #:transaction{:transaction-date (t/local-date 2016 3 4)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 102M}))

(dbtest delete-a-transaction
  (with-context delete-context
    (assert-deleted (find-transaction [(t/local-date 2016 3 3) "Kroger"]))
    (is (= [{:transaction-item/index 0
             :transaction-item/action :debit}
            {:transaction-item/index 2 ; Note that we didn't propagate
             :transaction-item/action :credit}]
           (->> (entities/select
                  {:transaction-item/account (find-account "Checking")}
                  :sort [:transaction-item/index])
                (map #(select-keys % [:transaction-item/index
                                      :transaction-item/action]))))
        "The corresponding account items are removed.")))

(dbtest delete-and-propagate-a-transaction
  (with-context delete-context
    (let [checking-items-before (items-by-account "Checking")
          trans (find-transaction [(t/local-date 2016 3 3) "Kroger"])]
      (delete-and-propagate trans)
      (testing "checking transaction item balances are adjusted"
        (is (= [#:transaction-item{:index 0 :quantity 1000M :balance 1000M}
                #:transaction-item{:index 1 :quantity  100M :balance 900M}
                #:transaction-item{:index 2 :quantity  102M :balance 798M}]
               checking-items-before)
            "The item to be deleted is present before the delete")
        (is (= [#:transaction-item{:index 0 :quantity 1000M :balance 1000M}
                #:transaction-item{:index 1 :quantity  102M :balance 898M}]
               (items-by-account "Checking"))
            "The deleted item is absent after the delete"))
      (testing "account balances are adjusted"
        (is (= 898M (:account/quantity (reload-account "Checking")))
            "The amount has been restored in the checking account")
        (is (= 102M (:account/quantity (reload-account "Groceries")))
            "The amount has been subscracted from the groceries account")))))

(def update-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2016 3 2)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2016 3 12)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 101M}
        #:transaction{:transaction-date (t/local-date 2016 3 22)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 102M}))

(dbtest items-not-required-for-existing-transaction
  (with-context update-context
    (let [trx (find-transaction [(t/local-date 2016 3 2) "Paycheck"])]
      (is (comparable? {:transaction/description "Wages"}
                       (entities/put (-> trx
                                        (assoc :transaction/description "Wages")
                                        (dissoc :transaction/items))))
          "An existing transaction can be updated without providing items"))))

(dbtest items-preserved-when-put-without-items
  (with-context update-context
    (let [trx (find-transaction [(t/local-date 2016 3 2) "Paycheck"])]
      (entities/put (-> trx
                        (assoc :transaction/description "Wages")
                        (dissoc :transaction/items)))
      (is (= 2
             (count (:transaction/items
                      (entities/find-by
                        {:transaction/transaction-date (t/local-date 2016 3 2)
                         :transaction/description "Wages"}))))
          "Items are preserved when a transaction is put without providing them"))))

(dbtest get-a-transaction
  (with-context update-context
    (let [retrieved (entities/find-by
                      {:transaction/transaction-date (t/local-date 2016 3 2)
                       :transaction/description "Paycheck"})]
      (is (comparable? {:transaction/value 1000M
                        :transaction/description "Paycheck"
                        :transaction/transaction-date (t/local-date 2016 3 2)}
                       retrieved)
          "The transaction can be retrieved")
      (is (= #{{:transaction-item/quantity 1000M
               :transaction-item/action :credit}
              {:transaction-item/quantity 1000M
               :transaction-item/action :debit}}
             (->> (:transaction/items retrieved)
                  (map #(select-keys % [:transaction-item/quantity
                                        :transaction-item/action]))
                  set))
          "The transaction items are included"))))

(def search-context
  (conj base-context
        #:transaction{:transaction-date #clj-money/local-date "2016-01-01"
                      :entity "Personal"
                      :description "Paycheck"
                      :quantity 160101M
                      :debit-account "Checking"
                      :credit-account "Salary"}
        #:transaction{:transaction-date #clj-money/local-date "2016-06-01"
                      :entity "Personal"
                      :description "Paycheck"
                      :quantity 160601M
                      :debit-account "Checking"
                      :credit-account "Salary"}
        #:transaction{:transaction-date #clj-money/local-date "2017-01-01"
                      :entity "Personal"
                      :description "Paycheck"
                      :quantity 170101M
                      :debit-account "Checking"
                      :credit-account "Salary"}
        #:transaction{:transaction-date #clj-money/local-date "2017-06-01"
                      :entity "Personal"
                      :description "Paycheck"
                      :quantity 170601M
                      :debit-account "Checking"
                      :credit-account "Salary"}
        #:transaction{:transaction-date #clj-money/local-date "2017-06-15"
                      :entity "Personal"
                      :description "Paycheck"
                      :quantity 170615M
                      :debit-account "Checking"
                      :credit-account "Salary"}))

(dbtest search-by-date
  (with-context search-context
    (is (seq-of-maps-like? [#:transaction{:transaction-date (t/local-date 2017 6 15)
                                          :description "Paycheck"
                                          :value 170615M}]
                           (entities/select #:transaction{:transaction-date (t/local-date 2017 6 15)
                                                        :entity (find-entity "Personal")}))
        "The transactions from the specified day are returned")))

(dbtest search-by-date-vector
  (with-context search-context
    (is (seq-of-maps-like?
          [#:transaction{:transaction-date (t/local-date 2017 6 1)}
           #:transaction{:transaction-date (t/local-date 2017 6 15)}]
          (entities/select #:transaction{:transaction-date [:between
                                                          (t/local-date 2017 6 1)
                                                          (t/local-date 2017 6 30)]
                                       :entity (find-entity "Personal")}
                           :sort [[:transaction/transaction-date :asc]]))
        "The transactions from the specified date range are returned")))

(dbtest update-a-transaction-change-quantity
  (with-context update-context
    (let [checking (find-account "Checking")
          groceries (find-account "Groceries")]
      (-> (find-transaction [(t/local-date 2016 3 12) "Kroger"])
          (assoc-in [:transaction/items
                     0
                     :transaction-item/quantity]
                    99.99M)
          (assoc-in [:transaction/items
                     1
                     :transaction-item/quantity]
                    99.99M)
          (put-and-propagate))
      (is (= [#:transaction-item{:index 0 :quantity 1000.00M :balance 1000.00M}
              #:transaction-item{:index 1 :quantity   99.99M :balance  900.01M}
              #:transaction-item{:index 2 :quantity  102.00M :balance  798.01M}]
             (items-by-account checking))
          "Checking account items reflect the changed quantity")
      (is (= [#:transaction-item{:index 0 :quantity  99.99M :balance  99.99M}
              #:transaction-item{:index 1 :quantity 102.00M :balance 201.99M}]
             (items-by-account groceries))
          "Grocery account items reflect the changed quantity")
      (assert-account-quantities checking 798.01M groceries 201.99M))))

(def replace-items-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2016 3 2)
                      :entity "Personal"
                      :description "Paycheck"
                      :items [#:transaction-item{:action :debit
                                                 :account "Checking"
                                                 :quantity 1000M}
                              #:transaction-item{:action :credit
                                                 :account "Salary"
                                                 :quantity 1000M
                                                 :memo "conf # 123"}]}))

(dbtest update-a-transaction-with-wholesale-item-replacement
  ; Reproduces #127: the receipts view rebuilds :transaction/items from
  ; scratch on edit (clj-money.receipts/->transaction), so the items sent
  ; to an update carry no :id and explicitly set previously-populated
  ; attributes, like memo, to nil.
  (with-context replace-items-context
    (let [trx (find-transaction [(t/local-date 2016 3 2) "Paycheck"])
          checking (find-account "Checking")
          salary (find-account "Salary")]
      (-> trx
          (assoc :transaction/items
                 [#:transaction-item{:action :debit
                                     :account checking
                                     :quantity 1000M
                                     :memo nil}
                  #:transaction-item{:action :credit
                                     :account salary
                                     :quantity 1000M
                                     :memo nil}])
          put-and-propagate)
      (is (= [nil nil]
             (->> (entities/find-by
                    {:transaction/transaction-date (t/local-date 2016 3 2)
                     :transaction/description "Paycheck"})
                  :transaction/items
                  (map :transaction-item/memo)))
          "The memo is cleared on the replacement items"))))

(dbtest update-a-transaction-change-date
  (with-context update-context
    (let [checking (find-account "Checking")
          groceries (find-account "Groceries")
          trx (find-transaction [(t/local-date 2016 3 22) "Kroger"])
          result (-> trx
                     (assoc :transaction/transaction-date (t/local-date 2016 3 10))
                     put-and-propagate)]
      (is (= [{:transaction-item/index 0
               :transaction-item/quantity 1000M
               :transaction-item/balance 1000M}
              {:transaction-item/index 1
               :transaction-item/quantity 102M
               :transaction-item/balance 898M}
              {:transaction-item/index 2
               :transaction-item/quantity 101M
               :transaction-item/balance 797M}]
             (items-by-account checking))
          "The checking account items are updated")
      (is (= [{:transaction-item/index 0
               :transaction-item/quantity 102M
               :transaction-item/balance 102M}
              {:transaction-item/index 1
               :transaction-item/quantity 101M
               :transaction-item/balance 203M}]
             (items-by-account groceries))
          "The groceries account items are updated")
      (assert-account-quantities checking 797M groceries 203M)
      (testing "transaction is updated"
        (is (= (t/local-date 2016 3 10)
               (:transaction/transaction-date (entities/find result)))
            "The updated transaction can be retrieved")))))

(def search-fn-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2020 1 1)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2020 1 2)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 200M}
        #:transaction{:transaction-date (t/local-date 2020 1 3)
                      :entity "Personal"
                      :description "Kroger returned item"
                      :debit-account "Checking"
                      :credit-account "Groceries"
                      :quantity 50M}))

(dbtest search-transactions-by-description
  (with-context search-fn-context
    (let [entity (find-entity "Personal")]
      (is (seq-of-maps-like? [{:transaction/description "Kroger returned item"}
                              {:transaction/description "Kroger"}]
                             (transactions/search #:transaction{:entity (util/->entity-ref entity)
                                                                :description "kroger"}))
          "A case-insensitive, partial match on description is applied, most recent first"))))

(dbtest search-transactions-by-description-does-not-miss-matches-past-the-item-scan-limit
  (with-context search-fn-context
    (let [entity (find-entity "Personal")]
      (binding [transactions/*item-scan-limit* 1]
        (is (seq-of-maps-like? [{:transaction/description "Kroger returned item"}
                                {:transaction/description "Kroger"}]
                               (transactions/search #:transaction{:entity (util/->entity-ref entity)
                                                                  :description "kroger"}))
            "A description-only search is not bounded by the item scan limit, since it
            queries transactions directly instead of joining through items")))))

(def limit-vs-description-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2020 1 1)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 50M}
        #:transaction{:transaction-date (t/local-date 2020 1 2)
                      :entity "Personal"
                      :description "Gas Station"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 40M}
        #:transaction{:transaction-date (t/local-date 2020 1 3)
                      :entity "Personal"
                      :description "Pharmacy"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 30M}))

(dbtest search-transactions-by-description-does-not-miss-matches-past-the-search-result-limit
  (with-context limit-vs-description-context
    (let [entity (find-entity "Personal")]
      (binding [transactions/*search-result-limit* 1]
        (is (seq-of-maps-like? [{:transaction/description "Kroger"}]
                               (transactions/search #:transaction{:entity (util/->entity-ref entity)
                                                                  :description "kroger"}))
            "The final result limit is applied after the description filter, not
            before, so a match older than *search-result-limit* more recent,
            non-matching transactions is still found")))))

(dbtest search-transactions-by-date
  (with-context search-fn-context
    (let [entity (find-entity "Personal")]
      (is (seq-of-maps-like? [{:transaction/description "Paycheck"}]
                             (transactions/search #:transaction{:entity (util/->entity-ref entity)
                                                                :transaction-date [:= (t/local-date 2020 1 1)]}))
          "Only the transaction on the specified date is returned"))))

(dbtest search-transactions-by-amount
  (with-context search-fn-context
    (let [entity (find-entity "Personal")]
      (is (seq-of-maps-like? [{:transaction/description "Kroger returned item"}]
                             (transactions/search {:transaction/entity (util/->entity-ref entity)
                                                   :transaction-item/quantity [:= 50M]}))
          "Only the transaction with an item matching the specified quantity is returned"))))

(dbtest search-transactions-by-account
  (with-context search-fn-context
    (let [entity (find-entity "Personal")
          salary (find-account "Salary")]
      (is (seq-of-maps-like? [{:transaction/description "Paycheck"}]
                             (transactions/search {:transaction/entity (util/->entity-ref entity)
                                                   :transaction-item/account (util/->entity-ref salary)}))
          "Only the transaction with an item referencing the specified account is returned"))))

(dbtest search-transactions-by-a-combination-of-filters
  (with-context search-fn-context
    (let [entity (find-entity "Personal")
          checking (find-account "Checking")]
      (is (seq-of-maps-like? [{:transaction/description "Kroger"}]
                             (transactions/search {:transaction/entity (util/->entity-ref entity)
                                                   :transaction-item/account (util/->entity-ref checking)
                                                   :transaction-item/quantity [:= 200M]}))
          "Only transactions matching all of the specified filters are returned"))))

(def account-and-date-search-context
  (into base-context
        (concat
          (for [n (range 1 6)]
            #:transaction{:transaction-date (t/local-date 2015 1 n)
                          :entity "Personal"
                          :description "Old Kroger"
                          :debit-account "Groceries"
                          :credit-account "Checking"
                          :quantity (+ 10M n)})
          [#:transaction{:transaction-date (t/local-date 2020 1 2)
                        :entity "Personal"
                        :description "Kroger"
                        :debit-account "Groceries"
                        :credit-account "Checking"
                        :quantity 200M}])))

(dbtest search-transactions-by-account-and-date-with-many-other-item-matches
  (with-context account-and-date-search-context
    (let [entity (find-entity "Personal")
          checking (find-account "Checking")]
      (binding [transactions/*item-scan-limit* 1]
        (is (seq-of-maps-like? [{:transaction/description "Kroger"}]
                               (transactions/search {:transaction/entity (util/->entity-ref entity)
                                                     :transaction/transaction-date [:between
                                                                                    (t/local-date 2020 1 1)
                                                                                    (t/local-date 2020 1 3)]
                                                     :transaction-item/account (util/->entity-ref checking)}))
            "The date/account search finds the matching transaction even though many
            older transactions on the same account fall outside the date range and
            outnumber the item scan limit")))))

(def short-circuit-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2016 3 2)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2016 3 9)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 101M}
        #:transaction{:transaction-date (t/local-date 2016 3 16)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 102M}
        #:transaction{:transaction-date (t/local-date 2016 3 23)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 103M}
        #:transaction{:transaction-date (t/local-date 2016 3 30)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 104M}))

; Trans. Date quantity  Debit     Credit
; 2016-03-02    1000  Checking  Salary
; 2016-03-09     101  Groceries Checking
; 2016-03-16     102  Groceries Checking move this to 3/8
; 2016-03-23     103  Groceries Checking
; 2016-03-30     104  Groceries Checking

(deftest update-a-transaction-short-circuit-propagation
  (let [storage (-> env
                    (get-in [:db :strategies :datomic-peer])
                    (db/reify-storage)
                    db/reset
                    spy/storage-spy)]
    (db/with-storage [storage]
      (with-propagation*
        storage
        #(with-context short-circuit-context
          (spy/clear storage)
          (-> (find-transaction [(t/local-date 2016 3 16)
                                 "Kroger"])
              (assoc :transaction/transaction-date
                     (t/local-date (t/local-date 2016 3 8)))
              put-and-propagate)
          (let [[[_ c1] [_ c2] :as cs] (spy/calls storage :put)
                checking (find-account "Checking")]
            (is (= 2 (count cs))
                "Two calls are made to write to storage (the primary and the propagation)")
            (is (seq-of-maps-like?
                  [#:transaction{:transaction-date (t/local-date 2016 3 8)
                                 :description "Kroger"}]
                  c1)
                "The first call puts the modified transaction")
            (is (seq-of-maps-like?
                  [#:transaction-item{:index 1
                                      :quantity 102M
                                      :balance 898M}
                   #:transaction-item{:index 2
                                      :quantity 101M
                                      :balance 797M}]
                  (filter (every-pred
                            (util/entity-type? :transaction-item)
                            (comp (partial util/id= checking)
                                  :transaction-item/account))
                          c2))
                "The second call includes the updated line items")
            (is (->> c2
                     (filter (every-pred
                               (util/entity-type? :transaction-item)
                               (comp (partial util/entity= checking)
                                     :transaction-item/account)
                               (comp #{3 4}
                                     :transaction-item/index)))
                     empty?)
                "The unchanged items are not updated")
            (is (->> c2
                     (filter (util/entity-type? :account))
                     empty?)
                "The account is not updated")))))))

(def change-account-context
  (conj base-context
        #:account{:name "Rent"
                  :type :expense
                  :entity "Personal"
                  :commodity "USD"}
        #:transaction{:transaction-date (t/local-date 2016 3 2)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2016 3 9)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 101M}
        #:transaction{:transaction-date (t/local-date 2016 3 16)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 102M}
        #:transaction{:transaction-date (t/local-date 2016 3 23)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 103M}))

(dbtest update-a-transaction-change-account
  (with-context change-account-context
    (let [[rent
           groceries] (find-accounts "Rent" "Groceries")]
      (-> (find-transaction [(t/local-date 2016 3 16)
                             "Kroger"])
          (assoc-in [:transaction/items
                     0
                     :transaction-item/account]
                    rent)
          put-and-propagate)
      (is (= [#:transaction-item{:index 0
                                 :quantity 101M
                                 :balance 101M}
              #:transaction-item{:index 1
                                 :quantity 103M
                                 :balance 204M}]
             (items-by-account groceries))
          "The items in the removed account reflect the removal")
      (is (= [#:transaction-item{:index 0
                                 :quantity 102M
                                 :balance 102M}]
             (items-by-account rent))
          "The items in the added account reflect the addition")
      (assert-account-quantities groceries 204M rent 102M))))

(def change-action-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2016 3 2)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2016 3 9)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 103M}
        #:transaction{:transaction-date (t/local-date 2016 3 16)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 12M}
        #:transaction{:transaction-date (t/local-date 2016 3 23)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 101M}))

(dbtest update-a-transaction-change-action
  (with-context change-action-context
    (let [checking (find-account "Checking")
          groceries (find-account "Groceries")]
      (-> (find-transaction [(t/local-date 2016 3 16)
                             "Kroger"])
          (update-in [:transaction/items]
                     (fn [items]
                       (map #(assoc %
                                    :transaction-item/action
                                    (if (= :credit (:transaction-item/action %))
                                      :debit
                                      :credit))
                            items)))
          put-and-propagate)
      (is (= [#:transaction-item{:index 0
                                 :quantity 103M
                                 :balance 103M}
              #:transaction-item{:index 1
                                 :quantity 12M
                                 :balance 91M}
              #:transaction-item{:index 2
                                 :quantity 101M
                                 :balance 192M}]
             (items-by-account groceries))
          "The groceries balances reflect the change in action")
      (is (= [#:transaction-item{:index 0
                                 :quantity 1000M
                                 :balance 1000M}
              #:transaction-item{:index 1
                                 :quantity 103M
                                 :balance 897M}
              #:transaction-item{:index 2
                                 :quantity 12M
                                 :balance 909M}
              #:transaction-item{:index 3
                                 :quantity 101M
                                 :balance 808M}]
             (items-by-account checking))
          "The checking balances reflect the change in action")
      (assert-account-quantities groceries 192M checking 808M))))

(def add-remove-item-context
  (conj base-context
        #:account{:name "Pets"
                  :entity "Personal"
                  :type :expense
                  :commodity "USD"}
        #:transaction{:transaction-date (t/local-date 2016 3 2)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2016 3 9)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 103M}
        #:transaction{:transaction-date (t/local-date 2016 3 16)
                      :entity "Personal"
                      :description "Kroger"
                      :items [#:transaction-item{:quantity 102M
                                                 :action :credit
                                                 :account "Checking"}
                              #:transaction-item{:quantity 90M
                                                 :action :debit
                                                 :account "Groceries"}
                              #:transaction-item{:quantity 12M
                                                 :action :debit
                                                 :account "Pets"}]}
        #:transaction{:transaction-date (t/local-date 2016 3 23)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 101M}))

(dbtest update-a-transaction-remove-item
  (with-context add-remove-item-context
    (-> (find-transaction [(t/local-date 2016 3 16) "Kroger"])
        (assoc-in [:transaction/items
                   1
                   :transaction-item/quantity]
                  102M)
        (update-in [:transaction/items]
                   (partial take 2))
        put-and-propagate)
    (let [checking (reload-account "Checking")
          pets (reload-account "Pets")]
      (is (= (- 1000M 103M 102M 101M)
             (:account/value checking))
          "The credit account balance is adjusted")
      (is (zero? (:account/value pets))
          "The debit account balance is adjusted")
      (is (= [{:transaction-item/index 0
               :transaction-item/quantity 1000M
               :transaction-item/balance 1000M}
              {:transaction-item/index 1
               :transaction-item/quantity 103M
               :transaction-item/balance 897M}
              {:transaction-item/index 2
               :transaction-item/quantity 102M
               :transaction-item/balance 795M}
              {:transaction-item/index 3
               :transaction-item/quantity 101M
               :transaction-item/balance 694M}]
             (map #(select-keys % [:transaction-item/index
                                   :transaction-item/quantity
                                   :transaction-item/balance])
                  (entities/select {:transaction-item/account checking}
                                   :sort [:transaction-item/index])))
          "The credit account items reflect the removal and are re-indexed")
      (is (empty? (entities/select {:transaction-item/account pets}))
          "The debit account items reflect the removal"))))

(dbtest update-a-transaction-add-item
  (with-context add-remove-item-context
    (let [[pets
           groceries
           checking] (find-accounts "Pets" "Groceries" "Checking")]
      (-> (find-transaction [(t/local-date 2016 3 9) "Kroger"])
          (assoc-in [:transaction/items
                     0
                     :transaction-item/quantity]
                    90M)
          (update-in [:transaction/items]
                     conj
                     {:transaction-item/action :debit
                      :transaction-item/account pets
                      :transaction-item/quantity 13M})
          put-and-propagate)
      (testing "item values"
        (is (= [#:transaction-item{:index 0 :quantity 13M :balance 13M}
                #:transaction-item{:index 1 :quantity 12M :balance 25M}]
               (items-by-account "Pets"))
            "The debit account reflects the added item")
        (is (= [#:transaction-item{:index 0 :quantity 1000M :balance 1000M}
                #:transaction-item{:index 1 :quantity  103M :balance  897M}
                #:transaction-item{:index 2 :quantity  102M :balance  795M}
                #:transaction-item{:index 3 :quantity  101M :balance  694M}]
               (items-by-account "Checking"))
            "The credit account reflects the added item"))
      (assert-account-quantities pets       25M
                                 groceries 281M
                                 checking  694M))))

(def balance-delta-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2016 1 1)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2016 1 15)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1001M}
        #:transaction{:transaction-date (t/local-date 2016 2 1)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1100M}
        #:transaction{:transaction-date (t/local-date 2016 2 15)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1102M}
        #:transaction{:transaction-date (t/local-date 2016 3 1)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1200M}))

(dbtest get-a-balance-delta
  (with-context balance-delta-context
    (let [salary (reload-account "Salary")
          january (transactions/balance-delta salary
                                              (t/local-date 2016 1 1)
                                              (t/local-date 2016 1 31))
          february (transactions/balance-delta salary
                                               (t/local-date 2016 2 1)
                                               (t/local-date 2016 2 29))]
      (is (= 2001M january) "The January value is the sum of polarized quantitys for the period")
      (is (= 2202M february) "The February value is the sum of the polarized quantitys for the period"))))

(dbtest get-a-balance-as-of
  (with-context balance-delta-context
    (let [checking (reload-account "Checking")]
      (is (= 2001M
             (transactions/balance-as-of checking 2016 1 31))
          "The January value is the balance for the last item in the period")
      (is (= 4203M
             (transactions/balance-as-of checking 2016 2 29))
          "The February value is the balance for the last item in the period"))))

; An account map passed as a criterion is walked when the criteria are
; normalized, and :account/allocations is keyed by (non-keyword) ids
(dbtest get-a-balance-as-of-for-an-account-with-allocations
  (with-context balance-delta-context
    (let [salary (find-account "Salary")
          checking (entities/put
                     (assoc (reload-account "Checking")
                            :account/allocations {(:id salary) 100M}))]
      (is (= 2001M
             (transactions/balance-as-of checking 2016 1 31))
          "The balance is returned without error"))))

; Regression test for #56: last-transaction-item-on-or-before must resolve
; ties between same-day items to the truly latest one. It's sorted by
; :transaction-item/index alone (assigned per-account in strict
; transaction-date order, so it already reflects date order); a previous
; version instead sorted by [:transaction/transaction-date :desc] -- an
; attribute reachable from a :transaction-item only via a join -- and, for
; that sort to work at all, needed :select-also to fetch the joined value.
; A missing or stray value there could make an older item outrank a truly
; more recent one, causing balance-as-of to report a stale balance.
(dbtest same-day-items-are-ordered-by-index-for-balance-as-of
  (with-context base-context
    (let [date (t/local-date 2016 3 2)]
      (put-and-propagate
        #:transaction{:transaction-date date
                      :description "Paycheck"
                      :entity (find-entity "Personal")
                      :items [#:transaction-item{:action :debit
                                                 :account (find-account "Checking")
                                                 :quantity 500M}
                              #:transaction-item{:action :credit
                                                 :account (find-account "Salary")
                                                 :quantity 500M}]})
      (put-and-propagate
        #:transaction{:transaction-date date
                      :description "Reversal"
                      :entity (find-entity "Personal")
                      :items [#:transaction-item{:action :credit
                                                 :account (find-account "Checking")
                                                 :quantity 500M}
                              #:transaction-item{:action :debit
                                                 :account (find-account "Salary")
                                                 :quantity 500M}]})
      (let [checking (reload-account "Checking")]
        (is (= 0M (transactions/balance-as-of checking date))
            "The balance reflects both same-day items, most recent last")))))

(dbtest create-multiple-transactions-then-recalculate-balances
  (with-context base-context
    (let [entity (find-entity "Personal")
          [checking
           salary
           groceries] (find-accounts "Checking" "Salary" "Groceries")]
      (mapv (comp entities/put
                  #(assoc % :transaction/entity entity))
            [#:transaction{:transaction-date (t/local-date 2017 1 1)
                           :description "Paycheck"
                           :debit-account checking
                           :credit-account salary
                           :quantity 1000M}
             #:transaction{:transaction-date (t/local-date 2017 1 15)
                           :description "Market Street"
                           :debit-account groceries
                           :credit-account checking
                           :quantity 100M}
             #:transaction{:transaction-date (t/local-date 2017 2 1)
                           :description "Paycheck"
                           :debit-account checking
                           :credit-account salary
                           :quantity 1000M}])
      (await-propagation)
      (is (= 1900M (:account/quantity (reload-account "Checking")))
          "The account balance is recalculated")
      (is (comparable? {:entity/transaction-date-range [(t/local-date 2017 1 1)
                                                        (t/local-date 2017 2 1)]}
                       (entities/find entity))
          "The entity transaction date boundaries are updated"))))

;; Propagation is asynchronous, so a transaction can be propagated while an
;; earlier transaction in the same account is saved, but not yet propagated.
(dbtest propagate-a-transaction-ahead-of-an-earlier-unpropagated-one
  (with-context base-context
    (let [entity (find-entity "Personal")
          [checking salary] (find-accounts "Checking" "Salary")
          earlier (entities/put #:transaction{:transaction-date (t/local-date 2017 1 1)
                                              :entity entity
                                              :description "Paycheck"
                                              :debit-account checking
                                              :credit-account salary
                                              :quantity 1000M}
                                ; saved, but not propagated
                                :publisher nil)]
      (put-and-propagate #:transaction{:transaction-date (t/local-date 2017 2 1)
                                       :entity entity
                                       :description "Paycheck"
                                       :debit-account checking
                                       :credit-account salary
                                       :quantity 500M})
      (is (comparable? {:entity/transaction-date-range [(t/local-date 2017 2 1)
                                                        (t/local-date 2017 2 1)]}
                       (entities/find entity))
          "The later transaction is propagated")
      ; now the earlier one catches up
      (entities/put-many {:publisher nil}
                         (prop/propagate [nil earlier]))
      (is (= [#:transaction-item{:index 0 :quantity 1000M :balance 1000M}
              #:transaction-item{:index 1 :quantity 500M :balance 1500M}]
             (items-by-account "Checking"))
          "The items are indexed in date order once both are propagated")
      (is (= 1500M (:account/quantity (reload-account "Checking")))
          "The account balance includes both transactions"))))

(def ^:private delayed-propagation-with-history-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2016 12 1)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 500M}))

(dbtest create-multiple-transactions-then-recalculate-balances-with-existing-history
  (with-context delayed-propagation-with-history-context
    (let [entity (find-entity "Personal")
          [checking
           salary] (find-accounts "Checking" "Salary")]
      (mapv (comp entities/put
                  #(assoc % :transaction/entity entity))
            [#:transaction{:transaction-date (t/local-date 2017 1 1)
                           :description "Paycheck"
                           :debit-account checking
                           :credit-account salary
                           :quantity 1000M}
             #:transaction{:transaction-date (t/local-date 2017 2 1)
                           :description "Paycheck"
                           :debit-account checking
                           :credit-account salary
                           :quantity 1000M}])
      (await-propagation)
      (is (= [#:transaction-item{:index 0 :quantity 500M :balance 500M}
              #:transaction-item{:index 1 :quantity 1000M :balance 1500M}
              #:transaction-item{:index 2 :quantity 1000M :balance 2500M}]
             (items-by-account "Checking"))
          "The pre-existing item keeps its index and balance and the new items are appended sequentially, without reprocessing existing history")
      (is (= 2500M (:account/quantity (reload-account "Checking")))
          "The account balance reflects the pre-existing item plus the new items exactly once"))))

(def ^:private recalculate-context
  (conj base-context
        #:transaction{:transaction-date (t/local-date 2017 1 1)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2017 2 1)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}))

(dbtest recalculate-an-account-expands-the-date-range-to-include-later-transactions
  (with-context recalculate-context
    (let [entity (find-entity "Personal")
          stale (-> (reload-account "Checking")
                    (assoc :account/transaction-date-range
                           [(t/local-date 2017 1 1) (t/local-date 2017 1 1)]))]
      (entities/put stale)
      (is (comparable? {:account/transaction-date-range [(t/local-date 2017 1 1)
                                                         (t/local-date 2017 1 1)]}
                       (reload-account "Checking"))
          "sanity check: the stale, narrowed date range was persisted")
      (transactions/propagate-account-from-start entity (entities/find stale))
      (is (comparable? {:account/transaction-date-range [(t/local-date 2017 1 1)
                                                          (t/local-date 2017 2 1)]}
                       (reload-account "Checking"))
          "The account transaction date range is expanded to include the later transaction")
      (is (comparable? {:entity/transaction-date-range [(t/local-date 2017 1 1)
                                                         (t/local-date 2017 2 1)]}
                       (entities/find entity))
          "The entity transaction date range is expanded to include the later transaction"))))

(def ^:private no-price-context
  (conj base-context
        #:commodity{:name "Acme Fund"
                    :entity "Personal"
                    :symbol "ACME"
                    :type :fund}
        #:account{:name "Investment"
                  :type :asset
                  :entity "Personal"
                  :commodity "ACME"}
        #:transaction{:transaction-date (t/local-date 2017 1 1)
                      :entity "Personal"
                      :description "Buy shares"
                      :debit-account "Investment"
                      :credit-account "Checking"
                      :quantity 10M}))

(dbtest recalculate-throws-when-a-commoditys-price-cannot-be-determined
  (with-context no-price-context
    (let [entity (find-entity "Personal")
          investment (reload-account "Investment")]
      (is (thrown-with-msg? ExceptionInfo
                            #"No price found for commodity"
                            (transactions/propagate-account-from-start entity investment))
          "The failure surfaces instead of being silently swallowed"))))

(dbtest full-propagation-continues-past-an-account-with-no-price-data
  (with-context no-price-context
    (is (= [(t/local-date 2017 1 1) (t/local-date 2017 1 1)]
           (:account/transaction-date-range (reload-account "Checking")))
        "The Checking account is propagated normally even though the Investment account cannot be")))

(dbtest recalculate-succeeds-for-the-home-currency-when-default-commodity-setting-is-unset
  (with-context recalculate-context
    (let [entity (-> (find-entity "Personal")
                     (update :entity/settings dissoc :settings/default-commodity)
                     entities/put)
          checking (reload-account "Checking")]
      (transactions/propagate-account-from-start entity checking)
      (is (= 2000M (:account/value (reload-account "Checking")))
          "The account value is calculated at 1:1 for its own currency, even
          though the entity has no :settings/default-commodity configured"))))

(def ^:private with-price-context
  (conj no-price-context
        #:price{:commodity "ACME"
                :trade-date (t/local-date 2017 1 1)
                :value 12M}))

(dbtest recalculate-succeeds-when-a-commoditys-price-is-available
  (with-context with-price-context
    (let [entity (find-entity "Personal")
          investment (reload-account "Investment")]
      (transactions/propagate-account-from-start entity investment)
      (is (= 120M (:account/value (reload-account "Investment")))
          "The account value is calculated using the commodity's price"))))

(def ^:private existing-reconciliation-context
  (conj (mapv (fn [entity]
                (cond-> entity
                  (= "Checking" (:account/name entity))
                  (assoc :account/transaction-date-range
                         [(t/local-date 2015 1 1)
                          (t/local-date 2017 12 31)])))
              base-context)
        #:account{:name "Rent"
                  :type :expense
                  :entity "Personal"}
        #:transaction{:transaction-date (t/local-date 2017 1 1)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:transaction-date (t/local-date 2017 1 2)
                      :entity "Personal"
                      :description "Landlord"
                      :debit-account "Rent"
                      :credit-account "Checking"
                      :quantity 500M}
        #:transaction{:transaction-date (t/local-date 2017 1 3)
                      :entity "Personal"
                      :description "Kroger"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 45M}
        #:transaction{:transaction-date (t/local-date 2017 1 10)
                      :entity "Personal"
                      :description "Safeway"
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 53M}
        #:reconciliation{:account "Checking"
                         :end-of-period (t/local-date 2017 1 1)
                         :balance 1000M
                         :status :completed
                         :items [[(t/local-date 2017 1 1)
                                  1000M]]}))

(dbtest the-quantity-of-a-reconciled-item-cannot-be-changed
  (with-context existing-reconciliation-context
    (-> (find-transaction [(t/local-date 2017 1 1) "Paycheck"])
        (assoc-in [:transaction/items
                   0
                   :transaction-item/quantity]
                  1010M)
        (assoc-in [:transaction/items
                   1
                   :transaction-item/quantity]
                  1010M)
        (assert-invalid
          {:transaction/items ["A reconciled quantity cannot be updated"]}))))

(dbtest the-action-of-a-reconciled-item-cannot-be-changed
  (with-context existing-reconciliation-context
    (-> (find-transaction [(t/local-date 2017 1 1) "Paycheck"])
        (update-in [:transaction/items]
                   (fn [items]
                     (map #(assoc %
                                  :transaction-item/action
                                  (if (= :credit (:transaction-item/action %))
                                    :debit
                                    :credit))
                          items)))
        (assert-invalid {:transaction/items ["A reconciled quantity cannot be updated"]}))))

(dbtest a-reconciled-transaction-item-cannot-be-deleted
  (with-context existing-reconciliation-context
    (let [transaction (find-transaction [(t/local-date 2017 1 1) "Paycheck"])]
      (is (thrown? IllegalStateException
                   (entities/delete transaction)))
      (is (entities/find transaction)
          "The transaction can be retrieved after failed delete attempt"))))

(def ^:private in-progress-reconciliation-context
  (conj existing-reconciliation-context
        #:reconciliation{:account "Checking"
                         :end-of-period (t/local-date 2017 1 31)
                         :balance 500M
                         :status :new
                         :items [[(t/local-date 2017 1 2)
                                  500M]]}))

(dbtest a-transaction-item-in-a-reconciliation-in-progress-can-be-deleted
  (with-context in-progress-reconciliation-context
    (let [transaction (find-transaction [(t/local-date 2017 1 2) "Landlord"])]
      (entities/delete transaction)
      (is (nil? (entities/find transaction))
          "The transaction cannot be retrieved after delete"))))

(dbtest the-quantity-of-an-item-in-a-reconciliation-in-progress-can-be-changed
  (with-context in-progress-reconciliation-context
    (let [transaction (find-transaction [(t/local-date 2017 1 2) "Landlord"])]
      (-> transaction
          (assoc-in [:transaction/items 0 :transaction-item/quantity] 510M)
          (assoc-in [:transaction/items 1 :transaction-item/quantity] 510M)
          entities/put)
      (is (= #{510M}
             (->> (entities/find transaction)
                  :transaction/items
                  (map :transaction-item/quantity)
                  set))
          "The quantity change is persisted"))))

(dbtest the-memo-of-a-reconciled-item-can-be-changed
  (with-context existing-reconciliation-context
    (let [transaction (find-transaction [(t/local-date 2017 1 1) "Paycheck"])]
      (-> transaction
          (assoc-in [:transaction/items 0 :transaction-item/memo] "Updated memo")
          entities/put)
      (is (= "Updated memo"
             (->> (entities/find transaction)
                  :transaction/items
                  (some :transaction-item/memo)))
          "The memo change is persisted"))))

(dbtest the-description-of-a-transaction-with-a-reconciled-item-can-be-changed
  (with-context existing-reconciliation-context
    (let [transaction (find-transaction [(t/local-date 2017 1 1) "Paycheck"])]
      (-> transaction
          (assoc :transaction/description "Paycheck (updated)")
          entities/put)
      (is (= "Paycheck (updated)"
             (:transaction/description (entities/find transaction)))
          "The description change is persisted"))))

(dbtest the-account-of-a-reconciled-item-cannot-be-changed
  (with-context existing-reconciliation-context
    (let [rent (find-account "Rent")]
      (-> (find-transaction [(t/local-date 2017 1 1) "Paycheck"])
          (assoc-in [:transaction/items 0 :transaction-item/account] rent)
          (assert-invalid
            {:transaction/items ["A reconciled item can only move within the reconciled account and its children"]})))))

(def ^:private family-reconciliation-context
  (conj base-context
        #:account{:name "Savings"
                  :type :asset
                  :entity "Personal"}
        #:account{:name "Car"
                  :type :asset
                  :parent "Savings"
                  :entity "Personal"}
        #:account{:name "Reserve"
                  :type :asset
                  :parent "Savings"
                  :entity "Personal"}
        #:transaction{:transaction-date (t/local-date 2017 1 1)
                      :entity "Personal"
                      :description "Interest"
                      :debit-account "Savings"
                      :credit-account "Salary"
                      :quantity 10M}
        #:transaction{:transaction-date (t/local-date 2017 1 2)
                      :entity "Personal"
                      :description "Car fund"
                      :debit-account "Car"
                      :credit-account "Salary"
                      :quantity 200M}
        #:reconciliation{:account "Savings"
                         :include-children? true
                         :end-of-period (t/local-date 2017 1 31)
                         :balance 210M
                         :status :completed
                         :items [[(t/local-date 2017 1 1) 10M]
                                 [(t/local-date 2017 1 2) 200M "Car"]]}))

(defn- move-item
  [trx from to]
  (update-in trx
             [:transaction/items]
             (partial mapv #(if (util/id= from (:transaction-item/account %))
                              (assoc % :transaction-item/account to)
                              %))))

(defn- assert-moved
  [[date description] from to]
  (let [trx (find-transaction [date description])
        [from to] (find-accounts from to)
        recon (find-reconciliation ["Savings" (t/local-date 2017 1 31)])]
    (entities/put (move-item trx from to))
    (is (seq-of-maps-like?
          [{:transaction-item/account (util/->entity-ref to)
            :transaction-item/reconciliation (util/->entity-ref recon)}]
          (filter #(util/id= to (:transaction-item/account %))
                  (:transaction/items (entities/find trx))))
        "The item is moved to the new account and stays reconciled")))

(dbtest a-reconciled-item-can-move-from-the-reconciled-account-to-a-child
  (with-context family-reconciliation-context
    (assert-moved [(t/local-date 2017 1 1) "Interest"] "Savings" "Reserve")))

(dbtest a-reconciled-item-can-move-from-a-child-to-a-sibling
  (with-context family-reconciliation-context
    (assert-moved [(t/local-date 2017 1 2) "Car fund"] "Car" "Reserve")))

(dbtest a-reconciled-item-can-move-from-a-child-to-the-reconciled-parent
  (with-context family-reconciliation-context
    (assert-moved [(t/local-date 2017 1 2) "Car fund"] "Car" "Savings")))

(dbtest a-reconciled-item-cannot-move-outside-the-reconciled-account
  (with-context family-reconciliation-context
    (let [[car checking] (find-accounts "Car" "Checking")]
      (-> (find-transaction [(t/local-date 2017 1 2) "Car fund"])
          (move-item car checking)
          (assert-invalid
            {:transaction/items ["A reconciled item can only move within the reconciled account and its children"]})))))

(def ^:private child-reconciliation-context
  (conj (pop family-reconciliation-context)
        #:reconciliation{:account "Car"
                         :end-of-period (t/local-date 2017 1 31)
                         :balance 200M
                         :status :completed
                         :items [[(t/local-date 2017 1 2) 200M]]}))

(dbtest an-item-reconciled-in-a-child-cannot-move-to-its-parent
  (with-context child-reconciliation-context
    (let [[car savings] (find-accounts "Car" "Savings")]
      (-> (find-transaction [(t/local-date 2017 1 2) "Car fund"])
          (move-item car savings)
          (assert-invalid
            {:transaction/items ["A reconciled item can only move within the reconciled account and its children"]})))))

(dbtest a-reconciled-item-cannot-change-quantity-when-moving-to-a-child
  (with-context family-reconciliation-context
    (let [[savings reserve] (find-accounts "Savings" "Reserve")]
      (-> (find-transaction [(t/local-date 2017 1 1) "Interest"])
          (move-item savings reserve)
          (update-in [:transaction/items]
                     (partial mapv #(assoc % :transaction-item/quantity 11M)))
          (assert-invalid
            {:transaction/items ["A reconciled quantity cannot be updated"]})))))

(def ^:private migrate-context
  (conj base-context
        #:account{:name "Savings"
                  :entity "Personal"
                  :type :asset}
        #:transaction{:entity "Personal"
                      :transaction-date (t/local-date 2015 1 1)
                      :description "Paycheck"
                      :quantity 1000M
                      :debit-account "Checking"
                      :credit-account "Salary"}
        #:transaction{:entity "Personal"
                      :transaction-date (t/local-date 2015 1 2)
                      :description "Kroger"
                      :quantity 100M
                      :debit-account "Groceries"
                      :credit-account "Checking"}))

(dbtest migrate-items-from-one-account-to-another
  (with-context migrate-context
    (let [checking (reload-account "Checking")
          savings (reload-account "Savings")]
      (transactions/migrate-account checking savings)
      (is (comparable? #:account{:quantity 0M}
                       (entities/find checking))
          "The \"from\" account has a zero balance after the transfer")
      (is (comparable? #:account{:quantity 900M}
                       (entities/find savings))
          "The \"to\" account has the balance the from account had before the transfer"))))

(def ^:private parent-only-context
  (conj base-context
        #:account{:name "Expenses"
                  :type :expense
                  :entity "Personal"
                  :system-tags #{:parent-only}}))

(dbtest cannot-use-parent-only-account-in-transaction-items
  (with-context parent-only-context
    (assert-invalid
      (assoc (attributes)
             :transaction/items
             [#:transaction-item{:action :debit
                                 :account (find-account "Expenses")
                                 :quantity 1000M}
              #:transaction-item{:action :credit
                                 :account (find-account "Salary")
                                 :quantity 1000M}])
      {:transaction/items
       ["A parent-only account cannot receive transaction items"]})))
