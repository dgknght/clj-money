(ns clj-money.calendar-test
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [cljs.test :refer-macros [deftest is testing]])
            [clj-money.dates :as dates]
            [clj-money.decimal :as d]
            [clj-money.calendar :as cal]))

(defn- ->dates
  [& ss]
  (mapv dates/local-date ss))

; A Wednesday
(def ^:private ref-date (dates/local-date "2024-05-15"))

(deftest get-the-range-of-dates-for-a-view
  (is (dates/equal? (->dates "2024-05-13" "2024-05-19")
                    (cal/date-range :week ref-date))
      "A week runs from Monday through Sunday")
  (is (dates/equal? (->dates "2024-04-29" "2024-06-02")
                    (cal/date-range :month ref-date))
      "A month runs from the Monday on or before its first day through the Sunday on or after its last"))

(deftest get-the-weeks-of-a-view
  (testing "a week"
    (let [[week :as weeks] (cal/weeks :week ref-date)]
      (is (= 1 (count weeks)))
      (is (dates/equal? (->dates "2024-05-13" "2024-05-14" "2024-05-15"
                                 "2024-05-16" "2024-05-17" "2024-05-18"
                                 "2024-05-19")
                        week))))
  (testing "a month"
    (let [weeks (cal/weeks :month ref-date)]
      (is (= 5 (count weeks)))
      (is (every? #(= 7 (count %)) weeks)
          "Each week has seven days")
      (is (dates/equal? (->dates "2024-04-29" "2024-06-02")
                        [(ffirst weeks) (last (last weeks))])
          "The weeks span the month's date range"))))

(deftest shift-a-date-by-a-view-period
  (is (dates/equal? (dates/local-date "2024-05-22")
                    (cal/shift :week ref-date 1)))
  (is (dates/equal? (dates/local-date "2024-05-01")
                    (cal/shift :week ref-date -2)))
  (is (dates/equal? (dates/local-date "2024-06-15")
                    (cal/shift :month ref-date 1)))
  (is (dates/equal? (dates/local-date "2024-04-15")
                    (cal/shift :month ref-date -1)))
  (is (dates/equal? (dates/local-date "2024-02-29")
                    (cal/shift :month (dates/local-date "2024-01-31") 1))
      "A month from the 31st is the last day of a shorter month"))

(def ^:private accounts-by-id
  {1 {:id 1 :account/type :asset}
   2 {:id 2 :account/type :expense :account/user-tags #{:mandatory}}
   3 {:id 3 :account/type :expense :account/user-tags #{:discretionary}}
   4 {:id 4 :account/type :income}
   5 {:id 5 :account/type :liability :account/user-tags #{:credit-card}}})

(defn- item
  [account-id action quantity]
  #:transaction-item{:account {:id account-id}
                     :action action
                     :quantity (d/d quantity)})

(def ^:private transactions
  [#:transaction{:transaction-date (dates/local-date "2024-05-15")
                 :description "Groceries and gas"
                 :items [(item 1 :credit 75)
                         (item 2 :debit 50)
                         (item 3 :debit 25)]}
   #:transaction{:transaction-date (dates/local-date "2024-05-15")
                 :description "Grocery refund"
                 :items [(item 1 :debit 10)
                         (item 2 :credit 10)]}
   #:transaction{:transaction-date (dates/local-date "2024-05-16")
                 :description "Paycheck"
                 :items [(item 1 :debit 1000)
                         (item 4 :credit 1000)]}
   #:transaction{:transaction-date (dates/local-date "2024-05-17")
                 :description "Dinner out"
                 :items [(item 5 :credit 40)
                         (item 3 :debit 40)]}])

(deftest calculate-spending
  (is (= (d/d 75)
         (cal/spending (first transactions) accounts-by-id))
      "The amounts debited to expense accounts are spending")
  (is (= (d/d -10)
         (cal/spending (second transactions) accounts-by-id))
      "An amount credited to an expense account reduces spending")
  (is (d/zero? (cal/spending (nth transactions 2) accounts-by-id))
      "A transaction without expense items has no spending")
  (is (d/zero? (cal/spending (first transactions) {}))
      "Items for unknown accounts are ignored")
  (is (= (d/d 50)
         (cal/spending (first transactions) accounts-by-id #{:mandatory}))
      "Given tags, only the items in tagged expense accounts count")
  (is (= (d/d 75)
         (cal/spending (first transactions)
                       accounts-by-id
                       #{:mandatory :discretionary}))
      "An item in an account with any of the tags counts")
  (is (= (d/d 40)
         (cal/spending (last transactions) accounts-by-id #{:credit-card}))
      "Every expense item counts when none of them has the tags"))

(deftest filter-transactions-by-account-tag
  (is (= ["Groceries and gas" "Grocery refund"]
         (map :transaction/description
              (cal/tagged transactions accounts-by-id #{:mandatory})))
      "Transactions with an item in a tagged account are included")
  (is (= ["Groceries and gas" "Grocery refund" "Dinner out"]
         (map :transaction/description
              (cal/tagged transactions
                          accounts-by-id
                          #{:mandatory :credit-card})))
      "A transaction with an account having any of the tags is included")
  (is (= 4 (count (cal/tagged transactions accounts-by-id #{})))
      "Without tags, all of the transactions are included"))

(deftest group-transactions-by-date
  (let [result (cal/by-date transactions)]
    (is (= ["Groceries and gas" "Grocery refund"]
           (map :transaction/description
                (result (cal/date-key (dates/local-date "2024-05-15"))))))
    (is (= ["Paycheck"]
           (map :transaction/description
                (result (cal/date-key (dates/local-date "2024-05-16"))))))))

(deftest calculate-daily-spending
  (let [result (cal/daily-spending transactions accounts-by-id)]
    (is (= (d/d 65)
           (result (cal/date-key (dates/local-date "2024-05-15")))))
    (is (d/zero? (result (cal/date-key (dates/local-date "2024-05-16")))))
    (is (= (d/d 40)
           (result (cal/date-key (dates/local-date "2024-05-17")))))))

(deftest calculate-daily-spending-for-tags
  (let [result (cal/daily-spending transactions
                                   accounts-by-id
                                   #{:mandatory})]
    (is (= (d/d 40)
           (result (cal/date-key (dates/local-date "2024-05-15"))))
        "Only the items in tagged expense accounts count")))

(deftest abbreviate-an-amount
  (is (= "$0" (cal/compact-amount (d/d 0))))
  (is (= "$19" (cal/compact-amount (d/d "19.17"))))
  (is (= "$110" (cal/compact-amount (d/d "110.00"))))
  (is (= "$1k" (cal/compact-amount (d/d "999.50"))))
  (is (= "$1.3k" (cal/compact-amount (d/d "1277.22"))))
  (is (= "$2.3k" (cal/compact-amount (d/d "2311.33"))))
  (is (= "$15k" (cal/compact-amount (d/d "15000"))))
  (is (= "$1.2M" (cal/compact-amount (d/d "1234567"))))
  (is (= "-$10" (cal/compact-amount (d/d "-10")))
      "A negative amount, as from a refund, keeps its sign"))

(deftest calculate-the-intensity-of-spending
  (is (== 0.5 (cal/intensity (d/d 50) (d/d 100))))
  (is (== 1 (cal/intensity (d/d 100) (d/d 100))))
  (is (== 0 (cal/intensity (d/d -10) (d/d 100)))
      "Refunds have no intensity")
  (is (== 0 (cal/intensity nil (d/d 100)))
      "A day without spending has no intensity")
  (is (== 0 (cal/intensity (d/d 10) d/zero))
      "Nothing has intensity when nothing was spent"))
