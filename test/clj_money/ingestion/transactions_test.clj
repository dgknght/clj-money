(ns clj-money.ingestion.transactions-test
  (:require [clojure.test :refer [deftest is]]
            [java-time.api :as t]
            [clj-money.ingestion.transactions :as trxs]))

(deftest the-schema-constrains-the-categories
  (is (= ["Household/Groceries" "Salary"]
         (get-in (trxs/schema {:category-accounts ["Household/Groceries" "Salary"]})
                 [:properties :transactions :items :properties :category :enum]))))

(deftest the-prompt-includes-the-expense-hints
  (is (re-find #"- Prefer Dining for restaurants"
               (trxs/prompt {:entity/settings {:settings/expense-hints ["Prefer Dining for restaurants"]}})))
  (is (not (re-find #"guidelines" (trxs/prompt {})))
      "Without hints, there are no guidelines"))

(deftest the-transactions-are-listed-one-per-line
  (is (= {:text "0. 2026-12-03 | KROGER #123 | -50.00\n2. 2026-12-04 | ACME PAYROLL | 1000"}
         (trxs/contents [{:index 0
                          :transaction-date (t/local-date 2026 12 3)
                          :description "KROGER #123"
                          :amount -50.00M}
                         {:index 2
                          :transaction-date (t/local-date 2026 12 4)
                          :description "ACME PAYROLL"
                          :amount 1000M}]))))
