(ns clj-money.bank-import-plan-test
  (:require [cljs.test :refer [deftest is]]
            [clj-money.bank-import-plan :as plan]))

(def ^:private a-plan
  [{:description "KROGER #123" :status :new :account {:id 1} :categorized-by :rule}
   {:description "ACME PAYROLL" :status :duplicate :transaction {:id 9}}
   {:description "MYSTERY SHOP" :status :uncategorized}
   {:description "SHELL OIL" :status :new :account {:id 2} :categorized-by :model}])

(deftest the-edits-start-with-each-editable-rows-account
  (is (= {0 {:account {:id 1}}
          2 {:account nil}
          3 {:account {:id 2}}}
         (plan/edits a-plan))
      "A duplicate can't be edited"))

(deftest unchanged-edits-are-no-changes
  (is (= [] (plan/changes a-plan (plan/edits a-plan)))))

(deftest edits-are-posted-as-changes
  (is (= [{:index 0 :skip? true}
          {:index 2 :account {:id 5}}
          {:index 3 :account {:id 6}}]
         (plan/changes a-plan
                       {0 {:account {:id 1} :skip? true}
                        1 {:skip? true}
                        2 {:account {:id 5 :account/name "Groceries"}}
                        3 {:account {:id 6}}}))
      "A skip, an account for an uncategorized row and another account for a new one are posted; a duplicate's edit isn't"))

(deftest an-uncategorized-row-cant-be-skipped
  (is (= [] (plan/changes a-plan {2 {:skip? true}}))
      "It isn't posted without an account anyway"))

(deftest the-columns-are-read-from-a-csv-header
  (is (= ["Date" "Description, Memo" "Amount \"USD\""]
         (plan/csv-columns "\uFEFF\n Date ,\"Description, Memo\",\"Amount \"\"USD\"\"\"\r\n1/2/2026,X,1.00")))
  (is (nil? (plan/csv-columns ""))))

(deftest rows-are-counted-by-status
  (is (= {:new 2 :duplicate 1 :uncategorized 1}
         (plan/row-counts a-plan))))
