(ns clj-money.import.gnucash-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.java.io :as io]
            [clojure.core.async :as a]
            [clojure.pprint :refer [pprint]]
            [java-time.api :as t]
            [dgknght.app-lib.core :refer [uuid]]
            [clj-money.factories.user-factory]
            [clj-money.import :refer [read-source]]
            [clj-money.import.gnucash]))

(defn- track-record
  [store {:as record :import/keys [ignore? record-type]}]
  (if ignore?
    store
    (update-in store
               [record-type]
               #((fnil conj []) % record))))

(defn- execute-import
  [input-path & {:as options}]
  (with-redefs [uuid (constantly "00000000000000000000000000000001")]
    (a/<!! (a/reduce
             track-record
             {}
             (read-source :gnucash
                          [(io/input-stream input-path)]
                          options)))))

(defn- execute-test
  [spec-path]
  (let [{:keys [input expectations]} (-> spec-path slurp read-string)
        result (execute-import input)]
    (doall (for [[k expected] expectations
                 :let [actual (get-in result [k])]]
             (is (= expected actual) (str "Incorrect results for " k))))))

(deftest read-gnucash-source-with-budget
  (execute-test "fixtures/gnucash_test/budget.edn"))

(deftest read-gnucash-source-with-commodities
  (execute-test "fixtures/gnucash_test/commodities.edn"))

(deftest read-gnucash-source-with-trading-actions
  (execute-test "fixtures/gnucash_test/commodities_ext.edn"))

(deftest read-gnucash-source-with-scheduled-transactions
  (execute-test "fixtures/gnucash_test/scheduled_transactions.edn"))

(deftest read-gnucash-source-with-a-parent-account-reconciliation
  (let [{:keys [account reconciliation transaction]}
        (execute-import "fixtures/include_children_reconciliation.gnucash")
        account-id (fn [n]
                     (->> account
                          (filter #(= n (:account/name %)))
                          first
                          :import/id))
        reconciled (->> transaction
                        (mapcat :transaction/items)
                        (filter :import/reconciliation-id))]
    (is (= [(account-id "Savings")]
           (map :import/account-id reconciliation))
        "Only the parent account has a reconciliation")
    (is (= #{(account-id "Checking")}
           (set (map :import/account-id reconciled)))
        "Only the reconciled items in the child account refer to a reconciliation")
    (is (= (set (map :import/id reconciliation))
           (set (map :import/reconciliation-id reconciled)))
        "The reconciled items refer to the parent account's reconciliation")))

; The reconciliation in this file is dated 2015-01-15 23:59:59 in Chicago
(deftest read-a-reconciliation-date-in-a-time-zone
  (let [end-of-period (fn [& {:as options}]
                        (-> (execute-import "fixtures/sample.gnucash" options)
                            :reconciliation
                            first
                            :reconciliation/end-of-period))]
    (is (= (t/local-date 2015 1 15)
           (end-of-period {:time-zone "America/Chicago"}))
        "The date is the one in the specified time zone")
    (is (= (t/local-date 2015 1 16)
           (end-of-period {:time-zone "America/New_York"}))
        "The same moment can be another date in another time zone")
    (is (= (t/local-date 2015 1 15)
           (end-of-period))
        "The time zone defaults to America/Chicago")))
