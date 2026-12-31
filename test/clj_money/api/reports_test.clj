(ns clj-money.api.reports-test
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.pprint :refer [pprint]]
            [java-time.api :as t]
            [integrant.core :as ig]
            [dgknght.app-lib.web :refer [path]]
            [dgknght.app-lib.test-assertions]
            [dgknght.app-lib.test]
            [clj-money.util :as util]
            [clj-money.entities :as entities]
            [clj-money.dates :refer [with-fixed-time]]
            [clj-money.test-helpers :refer [reset-db
                                            propagated
                                            put-and-propagate]]
            [clj-money.monitor-cache :as monitor-cache]
            [clj-money.report-cache :as report-cache]
            [clj-money.api.test-helper :refer [parse-body
                                               request
                                               jsonize-decimals]]
            [clj-money.test-context :refer [with-context
                                            basic-context
                                            find-account
                                            find-user
                                            find-entity
                                            find-budget]]
            [clj-money.web.test-handler :refer [app
                                                build-app]]))

(use-fixtures :each reset-db)

(def ^:private style
  (some-fn :report/style
           :style))

(defn- header?
  [r]
  (#{:header :summary "header" "summary"}
    (style r)))

(def ^:private caption
  (some-fn :report/caption
           :caption))

(def ^:private title
  (some-fn :report/title
           :title))

(def ^:private items
  (some-fn :report/items
           :items))

(defn- headers
  [rows]
  (->> rows
       (filter header?)
       (map caption)))

(defn- grant
  [context permissions]
  (conj context
        #:grant{:entity "Personal"
                :user "jane@doe.com"
                :permissions permissions}))

(def ^:private report-context
  (conj basic-context
        #:transaction{:transaction-date (t/local-date 2015 1 1)
                      :description "Paycheck"
                      :entity "Personal"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}))

(defn- get-income-statement
  [email & {:keys [content-type]
            :or {content-type "application/edn"}}]
  (let [entity (find-entity "Personal")]
    (-> (request :get (path :api
                            :entities
                            (:id entity)
                            :reports
                            :income-statement
                            "2016-01-01"
                            "2016-01-31")
                 :content-type content-type
                 :user (find-user email))
        app
        parse-body)))

(defn- assert-successful-income-statement
  [{:as response :keys [parsed-body]}]
  (is (http-success? response))
  (is (= ["Income" "Expense" "Net"]
         (headers parsed-body))
      "The body contains the income statement report for the specified entity"))

(defn- assert-blocked-income-statement
  [response]
  (is (http-not-found? response)))

(deftest a-user-can-get-an-income-statement-for-his-entity
  (with-context report-context
    (testing "default format"
      (assert-successful-income-statement
        (get-income-statement "john@doe.com")))
    (testing "json format"
      (assert-successful-income-statement
        (get-income-statement "john@doe.com"
                              :content-type "application/json")))))

(deftest a-user-cannot-get-an-income-statement-for-anothers-entity
  (with-context report-context
    (assert-blocked-income-statement (get-income-statement "jane@doe.com"))))

(def ^:private report-grant-context
  (grant report-context {:report #{:show}}))

(deftest a-user-granted-reports-can-get-an-income-statement-for-anothers-entity
  (with-context report-grant-context
    (assert-successful-income-statement (get-income-statement "jane@doe.com"))))

(def ^:private entity-grant-context
  (grant report-context {:entity #{:index :show}}))

(deftest a-user-granted-only-entity-access-cannot-get-an-income-statement-for-anothers-entity
  (with-context entity-grant-context
    (assert-blocked-income-statement (get-income-statement "jane@doe.com"))))

(defn- get-balance-sheet
  [email & {:keys [content-type app]
            :or {content-type "application/edn"
                 app app}}]
  (let [entity (find-entity "Personal")]
    (with-fixed-time "2016-02-02T00:00:00Z"
      (-> (request :get (path :api
                              :entities
                              (:id entity)
                              :reports
                              :balance-sheet
                              "2016-01-31")
                   :content-type content-type
                   :user (find-user email))
          app
          parse-body))))

(defn- assert-successful-balance-sheet
  [{:as response :keys [parsed-body]}]
  (is (http-success? response))
  (is (= ["Asset" "Liability" "Equity" "Liabilities + Equity"]
         (->> parsed-body
              (filter header?)
              (map caption)))
      "The body contains the balance sheet report"))

(defn- assert-blocked-balance-sheet
  [response]
  (is (http-not-found? response)))

(deftest a-user-can-get-a-balance-sheet-for-his-entity
  (with-context report-context
    (testing "default format"
      (assert-successful-balance-sheet
        (get-balance-sheet "john@doe.com")))
    (testing "json format"
      (assert-successful-balance-sheet
        (get-balance-sheet "john@doe.com"
                           :content-type "application/json")))))

(defn- asset-value
  [rows]
  (->> rows
       (filter (comp #{"Asset"} caption))
       first
       ((some-fn :report/value :value))))

(deftest balance-sheet-values-are-serialized-as-numbers-in-json
  (with-context report-context
    (let [{:keys [parsed-body]} (get-balance-sheet
                                  "john@doe.com"
                                  :content-type "application/json")]
      (is (number? (asset-value parsed-body))
          "The value is a JSON number")
      (is (== 1000 (asset-value parsed-body))
          "The value is correct"))))

(deftest balance-sheet-values-are-tagged-as-decimals-in-edn
  (with-context report-context
    (let [entity (find-entity "Personal")
          body (with-fixed-time "2016-02-02T00:00:00Z"
                 (-> (request :get (path :api
                                         :entities
                                         (:id entity)
                                         :reports
                                         :balance-sheet
                                         "2016-01-31")
                              :user (find-user "john@doe.com"))
                     app
                     :body
                     slurp))]
      (is (re-find #":report/value #clj-money/decimal \"1000" body)
          "The value is printed with the decimal tag")
      (is (= 1000M (asset-value (:parsed-body (get-balance-sheet "john@doe.com"))))
          "The value is read back as a decimal"))))

(deftest a-user-cannot-get-a-balance-sheet-for-anothers-entity
  (with-context report-context
    (assert-blocked-balance-sheet (get-balance-sheet "jane@doe.com"))))

(deftest a-user-granted-reports-can-get-a-balance-sheet-for-anothers-entity
  (with-context report-grant-context
    (assert-successful-balance-sheet (get-balance-sheet "jane@doe.com"))))

(deftest a-user-granted-only-entity-access-cannot-get-a-balance-sheet-for-anothers-entity
  (with-context entity-grant-context
    (assert-blocked-balance-sheet (get-balance-sheet "jane@doe.com"))))

(deftest cached-balance-sheets-reflect-new-transactions
  (with-context report-context
    (let [cache (ig/init-key ::report-cache/cache
                             {:publisher entities/*publisher*})
          app (comp propagated (build-app {:report-cache cache}))
          assets #(->> (get-balance-sheet "john@doe.com" :app app)
                       :parsed-body
                       (filter (comp #{"Asset"} caption))
                       first
                       :report/value)]
      (try
        (is (= 1000M (assets))
            "The balance sheet is computed")
        (put-and-propagate #:transaction{:transaction-date (t/local-date 2016 1 15)
                                         :entity (find-entity "Personal")
                                         :description "Paycheck"
                                         :quantity 500M
                                         :debit-account (find-account "Checking")
                                         :credit-account (find-account "Salary")})
        (is (report-cache/await-evictions cache))
        (is (= 1500M (assets))
            "The balance sheet includes the new transaction")
        (finally
          (ig/halt-key! ::report-cache/cache cache))))))

(def budget-context
  (conj report-context
        #:budget{:name "2016"
                 :entity "Personal"
                 :start-date (t/local-date 2016 1 1)
                 :period [12 :month]}))

(defn- get-budget-report
  [email & {:keys [content-type]
            :or {content-type "application/edn"}}]
  (let [budget (find-budget "2016")]
    (-> (request :get (path :api
                            :reports
                            :budget
                            (:id budget))
                 :content-type content-type
                 :user (find-user email))
        app
        parse-body)))

(defn- assert-successful-budget-report
  [{:as response :keys [parsed-body]}]
  (is (http-success? response))
  (is (= "2016: January to December"
         (title parsed-body))
      "The response contains the report tital")
  (is (= ["Income" "Total Income" "Expense" "Total Expense" "Net"]
         (headers (items parsed-body)))
      "The reponse contains the budget report at the :items key"))

(defn- assert-blocked-budget-report
  [response]
  (is (http-not-found? response)))

(deftest a-user-can-get-a-budget-report-for-his-entity
  (with-context budget-context
    (testing "default format"
      (assert-successful-budget-report
        (get-budget-report "john@doe.com")))
    (testing "json format"
      (assert-successful-budget-report
        (get-budget-report "john@doe.com"
                           :content-type "application/json")))))

(deftest a-user-cannot-get-a-budget-report-for-anothers-entity
  (with-context budget-context
    (assert-blocked-budget-report (get-budget-report "jane@doe.com"))))

(def ^:private budget-report-grant-context
  (grant budget-context {:report #{:show}}))

(deftest a-user-granted-reports-can-get-a-budget-report-for-anothers-entity
  (with-context budget-report-grant-context
    (assert-successful-budget-report (get-budget-report "jane@doe.com"))))

(def ^:private budget-grant-context
  (grant budget-context {:entity #{:index :show}
                         :budget #{:index :show}}))

(deftest a-user-granted-only-budget-access-cannot-get-a-budget-report-for-anothers-entity
  (with-context budget-grant-context
    (assert-blocked-budget-report (get-budget-report "jane@doe.com"))))

(def ^:private monitor-context
  (conj report-context
        #:budget{:name "2016"
                 :entity "Personal"
                 :start-date (t/local-date 2016 1 1)
                 :period [12 :month]
                 :items [#:budget-item{:account "Groceries"
                                       :periods (repeat 12 200M)}]}
        #:transaction{:transaction-date (t/local-date 2016 1 1)
                      :entity "Personal"
                      :description "Kroger"
                      :quantity 85M
                      :debit-account "Groceries"
                      :credit-account "Checking"}))

(defn- get-monitor-list
  [email & {:keys [content-type app]
            :or {content-type "application/edn"
                 app app}}]
  (let [entity (find-entity "Personal")]

    ; TODO: I'd like to move this into the context, but I've got to
    ; solve the chicken and egg problem first
    (entities/put (update-in entity
                             [:entity/settings
                              :settings/monitored-accounts]
                             (fnil conj #{})
                             (util/->entity-ref (find-account "Groceries"))))

    (with-fixed-time "2016-01-07T00:00:00Z"
      (-> (request :get (path :api
                              :entities
                              (:id entity)
                              :reports
                              :budget-monitors)
                   :content-type content-type
                   :user (find-user email))
          app
          parse-body))))

(defn- assert-successful-monitor-list
  [{:as response :keys [parsed-body]}
   & {:keys [expected]
      :or {expected [#:report{:caption "Groceries"
                              :period #:report{:total-budget 200M
                                               :actual 85M
                                               :percentage 0.2258M
                                               :prorated-budget 45.162M
                                               :actual-percent 0.425M}
                              :budget #:report{:total-budget 2400M
                                               :actual 85M
                                               :percentage 0.0191M
                                               :prorated-budget 45.902M
                                               :actual-percent 0.035417M}}]}}]
  (is (http-success? response))
  (is (seq-of-maps-like? expected (jsonize-decimals parsed-body))))

(defn- assert-blocked-monitor-list
  [response]
  (is (http-not-found? response)))

(deftest a-user-can-get-budget-monitors-for-his-entity
  (with-context monitor-context
    (testing "default format"
      (assert-successful-monitor-list (get-monitor-list "john@doe.com")))
    (testing "json format"
      (assert-successful-monitor-list
        (get-monitor-list "john@doe.com" :content-type "application/json")
        :expected [{:caption "Groceries"
                    :period {:totalBudget "200.00"
                             :actual "85.00"
                             :percentage "0.23"
                             :proratedBudget "45.16"
                             :actualPercent "0.42"}
                    :budget {:totalBudget "2,400.00"
                             :actual "85.00"
                             :percentage "0.02"
                             :proratedBudget "45.90"
                             :actualPercent "0.04"}
                    :_type "report"}]))))

(deftest cached-budget-monitors-reflect-new-transactions
  (with-context monitor-context
    (let [cache (ig/init-key ::monitor-cache/cache
                             {:publisher entities/*publisher*})
          app (comp propagated (build-app {:monitor-cache cache}))
          actual #(-> (get-monitor-list "john@doe.com" :app app)
                      :parsed-body
                      first
                      (get-in [:report/period :report/actual]))]
      (try
        (is (= 85M (actual))
            "The monitor is computed")
        (put-and-propagate #:transaction{:transaction-date (t/local-date 2016 1 2)
                                         :entity (find-entity "Personal")
                                         :description "Kroger"
                                         :quantity 15M
                                         :debit-account (find-account "Groceries")
                                         :credit-account (find-account "Checking")})
        (is (monitor-cache/await-evictions cache))
        (is (= 100M (actual))
            "The monitor includes the new transaction")
        (finally
          (ig/halt-key! ::monitor-cache/cache cache))))))

(deftest a-user-cannot-get-budget-monitors-for-anothers-entity
  (with-context monitor-context
    (assert-blocked-monitor-list (get-monitor-list "jane@doe.com"))))

(def ^:private monitor-report-grant-context
  (grant monitor-context {:report #{:show}}))

(deftest a-user-granted-reports-can-get-budget-monitors-for-anothers-entity
  (with-context monitor-report-grant-context
    (assert-successful-monitor-list (get-monitor-list "jane@doe.com"))))

(def ^:private monitor-entity-grant-context
  (grant monitor-context {:entity #{:index :show}}))

(deftest a-user-granted-only-entity-access-cannot-get-budget-monitors-for-anothers-entity
  (with-context monitor-entity-grant-context
    (assert-blocked-monitor-list (get-monitor-list "jane@doe.com"))))

(def ^:private portfolio-context
  (conj basic-context
        #:account{:name "IRA"
                  :type :asset
                  :system-tags #{:trading}
                  :entity "Personal"}
        #:commodity{:name "Apple, Inc."
                    :entity "Personal"
                    :symbol "AAPL"
                    :type :stock
                    :exchange :nasdaq}
        #:transaction{:transaction-date (t/local-date 2015 1 1)
                      :entity "Personal"
                      :description "Begining balance"
                      :quantity 1000M
                      :debit-account "IRA"
                      :credit-account "Opening Balances"}
        #:trade{:date (t/local-date 2015 2 1)
                :entity "Personal"
                :type :purchase
                :account "IRA"
                :commodity "AAPL"
                :shares 100M
                :value  1000M}))

(defn- get-portfolio-report
  [email & {:keys [content-type aggregate]
            :or {content-type "application/edn"}}]
  (let [entity (find-entity "Personal")]
    (-> (request :get (cond-> (path :api
                                    :entities
                                    (:id entity)
                                    :reports
                                    :portfolio)
                        aggregate (str "?aggregate=" aggregate))
                 :content-type content-type
                 :user (find-user email))
        app
        parse-body)))

(defn- assert-successful-portfolio-report
  [{:as response :keys [parsed-body]}]
  (is (http-success? response))
  (is (= #{"IRA" "AAPL"}
         (->> parsed-body
              (map (some-fn :account/name :name))
              set))
      "The body contains the accounts that hold cash or shares"))

(defn- assert-blocked-portfolio-report
  [response]
  (is (http-not-found? response)))

(deftest a-user-can-get-a-portfolio-report-for-his-entity
  (with-context portfolio-context
    (testing "default format"
      (assert-successful-portfolio-report
        (get-portfolio-report "john@doe.com")))
    (testing "json format"
      (assert-successful-portfolio-report
        (get-portfolio-report "john@doe.com"
                              :content-type "application/json")))))

; money-cli relies on the server to aggregate the report
(deftest a-user-can-get-an-aggregated-portfolio-report
  (with-context portfolio-context
    (doseq [content-type ["application/edn" "application/json"]
            [aggregate expected] {"by-account" ["IRA" "Total"]
                                  "by-commodity" ["USD" "AAPL" "Total"]}]
      (testing (str aggregate " as " content-type)
        (let [{:as response :keys [parsed-body]}
              (get-portfolio-report "john@doe.com"
                                    :aggregate aggregate
                                    :content-type content-type)]
          (is (http-success? response))
          (is (= expected (headers parsed-body))
              "The body contains the rows of the report"))))))

(deftest a-user-cannot-get-a-portfolio-report-for-anothers-entity
 (with-context portfolio-context
   (assert-blocked-portfolio-report (get-portfolio-report "jane@doe.com"))))

(def ^:private portfolio-report-grant-context
  (grant portfolio-context {:report #{:show}}))

(deftest a-user-granted-reports-can-get-a-portfolio-report-for-anothers-entity
  (with-context portfolio-report-grant-context
    (assert-successful-portfolio-report (get-portfolio-report "jane@doe.com"))))

(def ^:private portfolio-entity-grant-context
  (grant portfolio-context {:entity #{:index :show}}))

(deftest a-user-granted-only-entity-access-cannot-get-a-portfolio-report-for-anothers-entity
  (with-context portfolio-entity-grant-context
    (assert-blocked-portfolio-report (get-portfolio-report "jane@doe.com"))))
