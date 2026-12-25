(ns clj-money.entities.bank-imports-test
  (:require [clojure.test :refer [is]]
            [java-time.api :as t]
            [dgknght.app-lib.test-assertions]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.util :as util]
            [clj-money.entities :as entities]
            [dgknght.app-lib.validation :as v]
            [clj-money.test-context :refer [with-context
                                            basic-context
                                            find-account]]
            [clj-money.test-helpers :refer [dbtest]]))

(dbtest create-a-bank-import
  (with-context basic-context
    (let [groceries (util/->entity-ref (find-account "Groceries"))
          plan [{:transaction-date (t/local-date 2026 12 3)
                 :amount -50.25M
                 :description "KROGER #123"
                 :fit-id "F1"
                 :status :new
                 :account groceries
                 :categorized-by :history}]
          created (entities/put #:bank-import{:account (find-account "Checking")
                                              :status :ready
                                              :plan plan})]
      (is (= plan (:bank-import/plan created))
          "The plan is returned after the initial save")
      (is (comparable? #:bank-import{:status :ready
                                     :plan plan}
                       (entities/find created))
          "The plan keeps its dates, decimals and refs when the import is re-fetched"))))

(dbtest a-bank-import-needs-a-known-status
  (with-context basic-context
    (let [errors (try
                   (entities/put #:bank-import{:account (find-account "Checking")
                                               :status :unknown})
                   nil
                   (catch clojure.lang.ExceptionInfo e
                     (::v/errors (ex-data e))))]
      (is (seq (:bank-import/status errors))
          "The status is invalid"))))

(dbtest deleting-the-account-deletes-its-imports
  (with-context basic-context
    (let [checking (find-account "Checking")
          created (entities/put #:bank-import{:account checking
                                              :status :pending})]
      (entities/delete checking)
      (is (nil? (entities/find created))
          "The import is deleted with its account"))))
