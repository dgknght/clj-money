(ns clj-money.budgets.export-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [clojure.data.csv :as csv]
            [java-time.api :as t]
            [clj-money.entities :as entities]
            [clj-money.budgets.export :as export]
            [clj-money.test-context :refer [basic-context
                                            with-context
                                            find-budget]]
            [clj-money.test-helpers :refer [reset-db dbtest]]))

(use-fixtures :each reset-db)

(def ^:private budget
  #:budget{:name "2017 Plan"
           :entity "Personal"
           :period [3 :month]
           :start-date (t/local-date 2017 1 1)
           :items [#:budget-item{:account "Salary"
                                 :periods [1000M 1000M 1000M]}
                   #:budget-item{:account "Rent"
                                 :periods [500M 500M 500M]}
                   #:budget-item{:account "Groceries"
                                 :periods [200M 250M 150.5M]}
                   #:budget-item{:account "FIT"
                                 :periods [100M 100M 100M]}]})

(def ^:private context
  (conj basic-context budget))

(defn- tag
  [{:keys [account/name] :as m}]
  (case name
    "FIT" (assoc m :account/user-tags #{:tax})
    "Rent" (assoc m :account/user-tags #{:mandatory})
    m))

(def ^:private tagged-context
  (conj (mapv (fn [m]
                (cond
                  (:account/name m)
                  (tag m)

                  (= "Personal" (:entity/name m))
                  (assoc m :entity/settings {:settings/budget-tags [:tax :mandatory]})

                  :else m))
              basic-context)
        budget))

(def ^:private other-account-context
  (conj basic-context
        #:account{:name "Mortgage"
                  :entity "Personal"
                  :type :liability}
        (update-in budget [:budget/items] conj #:budget-item{:account "Mortgage"
                                                             :periods [300M 300M 300M]})))

(defn- export-rows []
  (-> (find-budget "2017 Plan")
      (select-keys [:id])
      (entities/find-by :entity-type :budget
                         :include #{:budget/items})
      export/csv
      csv/read-csv))

(def ^:private header
  ["Account" "Jan 2017" "Feb 2017" "Mar 2017" "Total"])

(def ^:private income-rows
  [["Income"]
   ["Salary" "1000.00" "1000.00" "1000.00" "3000.00"]
   ["Total Income" "1000.00" "1000.00" "1000.00" "3000.00"]])

(dbtest export-a-budget-grouped-by-account-type
  (with-context context
    (is (= (concat [header]
                   income-rows
                   [["Expenses"]
                    ["Groceries" "200.00" "250.00" "150.50" "600.50"]
                    ["Rent" "500.00" "500.00" "500.00" "1500.00"]
                    ["Tax/FIT" "100.00" "100.00" "100.00" "300.00"]
                    ["Total Expenses" "800.00" "850.00" "750.50" "2400.50"]
                    ["Net" "200.00" "150.00" "249.50" "599.50"]])
           (export-rows))
        "The items are grouped into income and expenses, followed by the net")))

(dbtest export-a-budget-grouped-by-budget-tags
  (with-context tagged-context
    (is (= (concat [header]
                   income-rows
                   [["Tax Expenses"]
                    ["Tax/FIT" "100.00" "100.00" "100.00" "300.00"]
                    ["Total Tax Expenses" "100.00" "100.00" "100.00" "300.00"]
                    ["Available After Tax" "900.00" "900.00" "900.00" "2700.00"]
                    ["Mandatory Expenses"]
                    ["Rent" "500.00" "500.00" "500.00" "1500.00"]
                    ["Total Mandatory Expenses" "500.00" "500.00" "500.00" "1500.00"]
                    ["Available After Mandatory" "400.00" "400.00" "400.00" "1200.00"]
                    ["Uncategorized"]
                    ["Groceries" "200.00" "250.00" "150.50" "600.50"]
                    ["Total Uncategorized" "200.00" "250.00" "150.50" "600.50"]
                    ["Net" "200.00" "150.00" "249.50" "599.50"]])
           (export-rows))
        "The expenses are grouped by the entity's budget tags, in order")))

(dbtest export-names-items-for-accounts-other-than-income-and-expense
  (with-context other-account-context
    (is (some #{["Mortgage" "300.00" "300.00" "300.00" "900.00"]}
              (export-rows))
        "The item is named for its account")))

(deftest get-the-file-name-for-a-budget
  (is (= "2017-plan-budget.csv"
         (export/file-name #:budget{:name "2017 Plan!"}))))
