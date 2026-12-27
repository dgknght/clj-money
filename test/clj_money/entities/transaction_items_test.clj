(ns clj-money.entities.transaction-items-test
  (:require [clojure.test :refer [is]]
            [java-time.api :as t]
            [dgknght.app-lib.test-assertions]
            [clj-money.test-helpers :refer [dbtest]]
            [clj-money.test-context :refer [with-context
                                            find-entity
                                            find-account
                                            basic-context]]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.entities :as entities]
            [clj-money.entities.transaction-items :as trx-items]))

(def ^:private context
  (conj basic-context
        #:transaction{:entity "Personal"
                      :description "Payment"
                      :transaction-date (t/local-date 2016 1 1)
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:transaction{:entity "Personal"
                      :description "Kroger"
                      :transaction-date (t/local-date 2016 1 2)
                      :debit-account "Groceries"
                      :credit-account "Checking"
                      :quantity 100M}))

(dbtest realize-trx-item-accounts
  (with-context context
    (is (= #{"Checking" "Salary" "Groceries"}
           (->> (entities/select
                  {:transaction/entity (find-entity "Personal")}
                  :entity-type :transaction-item
                  :sort [[:transaction-item/index :asc]])
                (trx-items/realize-accounts)
                (map (comp :account/name
                           :transaction-item/account))
                set)))))

; Regression test for #486: in Datomic, a reverse ref in :select-also is
; pulled rather than found, so the attributes listed after it were paired
; with the wrong values.
(dbtest select-a-reverse-ref-before-other-attributes
  (with-context context
    (let [items (entities/select
                  {:transaction-item/account (find-account "Checking")}
                  :entity-type :transaction-item
                  :select-also [:transaction-item/transaction
                                :transaction/description
                                :transaction/transaction-date]
                  :sort [[:transaction-item/index :asc]])]
      (is (seq-of-maps-like?
            [{:transaction/description "Payment"
              :transaction/transaction-date (t/local-date 2016 1 1)}
             {:transaction/description "Kroger"
              :transaction/transaction-date (t/local-date 2016 1 2)}]
            items)
          "The attributes after the reverse ref have their own values")
      (is (every? (comp :id :transaction-item/transaction) items)
          "The reverse ref is included"))))
