(ns clj-money.api.budget-exports-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [clojure.data.csv :as csv]
            [java-time.api :as t]
            [dgknght.app-lib.web :refer [path]]
            [dgknght.app-lib.test]
            [clj-money.api.test-helper :refer [request]]
            [clj-money.test-context :refer [basic-context
                                            with-context
                                            find-budget
                                            find-user]]
            [clj-money.test-helpers :refer [reset-db dbtest]]
            [clj-money.web.test-handler :refer [app]]))

(use-fixtures :each reset-db)

(def ^:private context
  (conj basic-context
        #:budget{:name "2017 Plan"
                 :entity "Personal"
                 :period [3 :month]
                 :start-date (t/local-date 2017 1 1)
                 :items [#:budget-item{:account "Salary"
                                       :periods [1000M 1000M 1000M]}]}))

(defn- export
  [email]
  (-> (request :get (path :api
                          :budgets
                          (:id (find-budget "2017 Plan"))
                          :export)
               :user (find-user email))
      app))

(dbtest a-user-can-export-a-budget-in-his-entity
  (with-context context
    (let [{:keys [body headers] :as res} (export "john@doe.com")]
      (is (http-success? res))
      (is (re-find #"^text/csv" (get-in headers ["Content-Type"]))
          "The response is CSV")
      (is (= "attachment; filename=\"2017-plan-budget.csv\""
             (get-in headers ["Content-Disposition"]))
          "The response is a file named for the budget")
      (is (= ["Account" "Jan 2017" "Feb 2017" "Mar 2017" "Total"]
             (first (csv/read-csv body)))
          "The body is the exported budget"))))

(deftest a-user-cannot-export-a-budget-in-anothers-entity
  (with-context context
    (is (http-not-found? (export "jane@doe.com")))))
