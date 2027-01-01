(ns clj-money.import-test
  (:require [clojure.test :refer [deftest is use-fixtures testing]]
            [clojure.java.io :as io]
            [clojure.string :as string]
            [clojure.core.async :as a]
            [clojure.pprint :refer [pprint]]
            [java-time.api :as t]
            [clj-factory.core :refer [factory]]
            [integrant.core :as ig]
            [dgknght.app-lib.test-assertions]
            [clj-money.progress :as prog]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.images :as images]
            [clj-money.images.sql]
            [clj-money.util :as util]
            [clj-money.io :refer [read-bytes]]
            [clj-money.test-context :refer [with-context
                                            find-import]]
            [clj-money.factories.user-factory]
            [clj-money.test-helpers :refer [reset-db
                                            account-ref]]
            [clj-money.accounts :refer [system-tagged?]]
            [clj-money.entities :as entities]
            [clj-money.lots :as lots]
            [clj-money.entities.schema :as schema]
            [clj-money.reports.balance-sheet :as balance-sheet]
            [clj-money.reports.income-statement :as income-statement]
            [clj-money.otel-helpers :refer [capture]]
            [clj-money.import :refer [import-data] :as imp]
            [clj-money.import.gnucash]
            [clj-money.import.edn]))

(use-fixtures :each reset-db)

(def ^:private base-context
  [(factory :user, {:user/email "john@doe.com"})])

(def ^:private expected-inc-stmt
  [{:report/caption "Income"
    :report/value 2000M
    :report/style :header}
   {:report/caption "Salary"
    :report/value 2000M
    :report/style :data
    :report/depth 0}
   {:report/caption "Expense"
    :report/value 290M
    :report/style :header}
   {:report/caption "Groceries"
    :report/value 290M
    :report/style :data
    :report/depth 0}
   {:report/caption "Net"
    :report/value 1710M
    :report/style :summary}])

(def ^:private expected-bal-sheet
  [{:report/caption "Asset"
    :report/value 1810.00M
    :report/style :header}
   {:report/caption "Checking"
    :report/value 1810.00M
    :report/style :data
    :report/depth 0}
   {:report/caption "Liability"
    :report/value 100.00M
    :report/style :header}
   {:report/caption "Credit Card"
    :report/value 100.00M
    :report/style :data
    :report/depth 0}
   {:report/caption "Equity"
    :report/value 1710.00M
    :report/style :header}
   {:report/caption "Retained Earnings"
    :report/value 1710.00M
    :report/style :data
    :report/depth 0}
   {:report/caption "Liabilities + Equity"
    :report/value 1810.00M
    :report/style :summary}])

(defn- expected-accounts []
  (let [usd (util/->entity-ref
              (entities/find-by
                {:commodity/symbol "USD"}))]
    [#:account{:name "Checking"
               :type :asset
               :commodity usd
               :quantity 1810M
               :value 1810M
               :transaction-date-range [(t/local-date 2015 1 1)
                                        (t/local-date 2015 1 15)]}
     #:account{:name "Credit Card"
               :type :liability
               :commodity usd
               :quantity 100M
               :value 100M
               :transaction-date-range [(t/local-date 2015 1 18)
                                        (t/local-date 2015 1 18)]}
     #:account{:name "Groceries"
               :type :expense
               :commodity usd
               :quantity 290M
               :value 290M
               :transaction-date-range [(t/local-date 2015 1 4)
                                        (t/local-date 2015 1 18)]}
     #:account{:name "Salary"
               :type :income
               :commodity usd
               :quantity 2000M
               :value 2000M
               :transaction-date-range [(t/local-date 2015 1 1)
                                        (t/local-date 2015 1 15)]}]))

(defn- execute-import
  [imp & args]
  (let [{:keys [wait-chan]} (apply import-data imp args)]
    (first (a/alts!! [wait-chan (a/timeout 5000)]))))

(defn- drain-chan
  "Synchronously reads chan on the calling thread, accumulating values into a
  vector, until pred returns true for a received value, the channel closes,
  or timeout-ms elapses. The value that satisfies pred, if any, is included
  in the result."
  [ch finished? & {:keys [timeout-ms] :or {timeout-ms 5000}}]
  (let [deadline (a/timeout timeout-ms)]
    (loop [acc []]
      (let [[x c] (a/alts!! [ch deadline])]
        (cond
          (= c deadline) acc              ; timed out
          (nil? x) acc                    ; channel closed
          (finished? x) (conj acc x)      ; process finished
          :else (recur (conj acc x))))))) ; restart the loop

(defn- test-import []
  (let [imp (find-import "Personal")
        {:keys [entity notifications]} (execute-import imp)]
    (is (empty? notifications) "No errors or warnings are reported")
    (testing "the return value"
      (is (comparable? {:entity/name "Personal"}
                       entity)
          "It returns the new entity"))
    (testing "entities"
      (is (comparable? #:entity{:name "Personal"
                                :transaction-date-range [(t/local-date 2015 1 1)
                                                         (t/local-date 2015 1 18)]
                                :settings #:settings{:default-commodity (util/->entity-ref (entities/find-by #:commodity{:symbol "USD" :entity entity}))}}
                       (entities/find entity)))
      "The entity can be retrieved"
      (is (seq-of-maps-like? (expected-accounts)
                             (entities/select {:account/entity entity}
                                              :sort [:account/name]))
          "The accounts can be retrieved")
      (is (seq-of-maps-like? [#:reconciliation{:account (util/->entity-ref (entities/find-by {:account/name "Checking"}))
                                               :status :completed
                                               :end-of-period (t/local-date 2015 1 15)
                                               :balance 800M}]
                             (entities/select
                               {:account/entity entity}
                               :entity-type :reconciliation))
          "Reconciliations can be retrieved"))
    (testing "reports"
      (is (seq-of-maps-like? expected-inc-stmt
                             (income-statement/report entity
                                                      (t/local-date 2015 1 1)
                                                      (t/local-date 2017 12 31)))
          "An income statement can be produced")
      (is (seq-of-maps-like? expected-bal-sheet
                             (balance-sheet/report entity
                                                   (t/local-date 2017 12 31)))
          "A balance sheet can be produced"))))

(def ^:private gnucash-context
  (conj base-context
        #:image{:content (-> "fixtures/sample.gnucash"
                             io/input-stream
                             read-bytes)
                :user "john@doe.com"
                :content-type "application/gnucash"
                :original-filename "sample.gnucash"}
        #:import{:entity-name "Personal"
                 :user "john@doe.com"
                 :images ["sample.gnucash"]
                 :options {:lt-capital-gains-account "Investment/Long-Term Gains"
                           :st-capital-gains-account "Investment/Short-Term Gains"
                           :lt-capital-loss-account "Investment/Long-Term Losses"
                           :st-capital-loss-account "Investment/Short-Term Losses"}}))

(deftest import-a-simple-gnucash-file
  (with-context gnucash-context
    (test-import)))

(deftest use-the-time-zone-of-the-import
  (with-context gnucash-context
    (let [entity (-> (find-import "Personal")
                     (assoc-in [:import/options :time-zone] "America/New_York")
                     execute-import
                     :entity)]
      (is (= [(t/local-date 2015 1 16)]
             (map :reconciliation/end-of-period
                  (entities/select {:account/entity entity}
                                   :entity-type :reconciliation)))
          "The reconciliation has the date in the specified time zone"))))

(deftest changes-are-not-published-during-an-import
  (with-context gnucash-context
    (let [publisher (ig/init-key ::entities/publisher {})
          ch (entities/sub publisher (keys schema/entities))]
      (try
        (binding [entities/*publisher* publisher]
          (execute-import (find-import "Personal"))
          ; proves the capture works: a change made outside the import is
          ; published
          (entities/put (assoc (entities/find-by {:entity/name "Personal"})
                               :entity/name "Captured")))
        (let [[before after] (first (a/alts!! [ch (a/timeout 1000)]))]
          (is (= ["Personal" "Captured"]
                 (map :entity/name [before after]))
              "The first change published is the one made after the import"))
        (finally
          (entities/unsub publisher ch)
          (ig/halt-key! ::entities/publisher publisher))))))

(deftest track-import-progress
  (with-context gnucash-context
    (let [state (atom {})
          tracker (reify prog/Tracker
                    (expect [_ k c]
                      (swap! state assoc-in [:expect k] c))
                    (increment [_ k]
                      (swap! state update-in [:increment k] (fnil inc 0)))
                    (increment [_ k c]
                      (swap! state update-in [:increment k] (fnil + 0) c))
                    (get [_] #_noop)
                    (warn [_ _msg] #_noop)
                    (fail [&  _msg] #_noop)
                    (finish [_] #_noop))
          progress-chan (a/chan 1 (imp/progress-xf tracker))
          {:keys [wait-chan]} (import-data (find-import "Personal") :out-chan progress-chan)
          _ (drain-chan progress-chan #(= :termination-signal (:import/record-type %)))]
      (a/alts!! [wait-chan (a/timeout 5000)])
      (let [{:keys [expect increment]} @state]
        (is (= 1 (expect :commodity))
            "Expectation is given for 1 commodity")
        (is (= 1 (increment :commodity))
            "Commodity count is incremented once")
        (is (= 9 (expect :account))
            "Expectation is given for 9 accounts")
        (is (= 9 (increment :account))
            "Account count is incremented 9 times")
        (is (= 6 (expect :transaction))
            "Expectation is given for 6 transactions")
        (is (= 6 (increment :transaction))
            "Transaction count is incremented 6 times")
        (is (= 1 (expect :finalize-reconciliation))
            "Expectation is given for 1 reconciliation")
        (is (= 1 (increment :finalize-reconciliation))
            "Reconciliation finalization count is incremented 1 time")))))

(deftest halt-on-failure
  (with-context gnucash-context
    (let [og-put-many entities/put-many]
      (with-redefs [entities/put-many (fn [& args]
                                        (if (and (= 2 (count args))
                                                 (util/entity-type? (first (second args))
                                                                    :commodity))
                                          (throw (ex-info "Induced error" {:one 1}))
                                          (apply og-put-many args)))]
        (let [imp (find-import "Personal")
              out-chan (a/chan)
              {:keys [wait-chan]} (import-data imp :out-chan out-chan)
              records (drain-chan out-chan #(= :termination-signal (:import/record-type %)))
              [result] (a/alts!! [wait-chan (a/timeout 5000)])]
          (is (seq-of-maps-like? [{:notification/severity :fatal
                                   :notification/message "An error occurred while trying to save record of type \"commodity\": Induced error"
                                   :notification/data {}}]
                                 (:notifications result))
              "The error notification is included in the final result")
          (is (seq-of-maps-like? [{:import/record-type :declaration}
                                  {:import/record-type :declaration}
                                  {:import/record-type :declaration}
                                  {:notification/severity :fatal
                                   :notification/message "An error occurred while trying to save record of type \"commodity\": Induced error"
                                   :notification/data {:record {:import/record-type :commodity}}}
                                  {:import/record-type :termination-signal}]
                                 records)
              "The error notification is sent to the out-chan"))))))

(deftest halt-when-the-source-content-is-missing
  (with-context gnucash-context
    (with-redefs [images/get (constantly nil)]
      (let [out-chan (a/chan 10)
            {:keys [wait-chan]} (import-data (find-import "Personal")
                                             :out-chan out-chan)
            records (drain-chan out-chan #(= :termination-signal (:import/record-type %)))
            [result] (a/alts!! [wait-chan (a/timeout 5000)])
            expected {:notification/severity :fatal
                      :notification/message "The source file is no longer available: sample.gnucash"}]
        (is (seq-of-maps-like? [expected]
                               (:notifications result))
            "The error notification is included in the final result")
        (is (seq-of-maps-like? [expected
                                {:import/record-type :termination-signal}]
                               records)
            "The error notification is sent to the out-chan")))))

(defn- finalizing-reconciliation?
  [x]
  (and (util/entity-type? x :reconciliation)
       (= :completed (:reconciliation/status x))))

(defn- import-with-failing-reconciliation
  [error-fn]
  (let [og-put entities/put]
    (with-redefs [entities/put (fn [x & args]
                                 (if (finalizing-reconciliation? x)
                                   (error-fn)
                                   (apply og-put x args)))]
      (let [out-chan (a/chan 100)
            {:keys [wait-chan]} (import-data (find-import "Personal")
                                             :out-chan out-chan)
            records (drain-chan out-chan
                                #(= :termination-signal (:import/record-type %)))]
        (a/alts!! [wait-chan (a/timeout 5000)])
        records))))

(defn- notifications
  [records]
  (filter #(= :notification (:import/record-type %))
          records))

(deftest report-an-assertion-error-while-finalizing-a-reconciliation
  (with-context gnucash-context
    (let [records (import-with-failing-reconciliation
                    #(throw (AssertionError. "Induced assertion error")))]
      (is (seq-of-maps-like? [{:notification/severity :error
                               :notification/message "Unable to reconcile account Checking."}]
                             (notifications records))
          "The error is reported as a notification")
      (is (= :termination-signal (:import/record-type (last records)))
          "The import finishes"))))

(deftest report-an-error-while-finalizing-reconciliations
  (with-context gnucash-context
    (let [records (import-with-failing-reconciliation
                    #(throw (Error. "Induced error")))]
      (is (seq-of-maps-like? [{:notification/severity :fatal
                               :notification/message "Unable to finalize reconciliations."}]
                             (notifications records))
          "The error is reported as a fatal notification")
      (is (= :termination-signal (:import/record-type (last records)))
          "The import finishes"))))

(deftest report-a-timeout-while-finalizing-reconciliations
  (with-context gnucash-context
    (let [release (promise)]
      (try
        (with-redefs [imp/reconciliation-timeout-ms 100]
          (let [records (import-with-failing-reconciliation
                          #(do (deref release)
                               (throw (ex-info "Released" {}))))]
            (is (seq-of-maps-like? [{:notification/severity :fatal
                                     :notification/message "Timed out waiting for reconciliations to finish."}]
                                   (notifications records))
                "The timeout is reported as a fatal notification")
            (is (= :termination-signal (:import/record-type (last records)))
                "The import finishes")))
        (finally
          (deliver release true))))))

;; Telemetry

(defn- capture-import
  "Runs the Personal import, returning the import spans by name and the
  import duration points, as captured by otel-helpers/capture"
  []
  (let [{:keys [spans metrics]}
        (capture #(execute-import (find-import "Personal")
                                  :out-chan (a/chan (a/sliding-buffer 10))))]
    {:spans (->> spans
                 (filter #(string/starts-with? (:name %) "import/"))
                 (map (juxt :name identity))
                 (into {}))
     :points (get-in metrics ["import.duration" :points])}))

(deftest trace-an-import
  (with-context gnucash-context
    (let [{:keys [spans points]} (capture-import)
          root (spans "import/data")]
      (is (= {:status :unset
              :attributes {"import.source_type" "gnucash"
                           "import.file_count" 1
                           "entity.id" (str (:id (entities/find-by {:entity/name "Personal"})))}}
             (select-keys root [:status :attributes]))
          "The import is traced with its source type, file count and entity")
      (is (= #{(:span-id root)}
             (->> ["import/records" "import/propagate" "import/reconciliations"]
                  (map (comp :parent-span-id spans))
                  set))
          "Each phase of the import is traced within the import")
      ; The 5 GnuCash placeholder accounts (e.g. "Assets") are ignored
      (is (= {"import.records.account" 4
              "import.records.commodity" 1
              "import.records.transaction" 6}
             (-> (spans "import/records")
                 :attributes
                 (select-keys ["import.records.account"
                               "import.records.commodity"
                               "import.records.transaction"])))
          "The records imported, not those ignored, are counted by type")
      (is (= [{:count 1
               :attributes {"import.source_type" "gnucash"}}]
             (map #(select-keys % [:count :attributes]) points))
          "The duration of the import is recorded"))))

(defn- assert-failed-import
  [{:keys [spans points]} error-type message]
  (is (= {:status :error
          :status-description message
          :error-type error-type}
         {:status (get-in spans ["import/data" :status])
          :status-description (get-in spans ["import/data" :status-description])
          :error-type (get-in spans ["import/data" :attributes "error.type"])})
      "The import span reports the failure")
  (is (= [{"import.source_type" "gnucash"
           "error.type" error-type}]
         (map :attributes points))
      "The duration is recorded with the error type"))

(deftest trace-an-import-with-missing-content
  (with-context gnucash-context
    (with-redefs [images/get (constantly nil)]
      (assert-failed-import (capture-import)
                            "missing_content"
                            "The source file is no longer available: sample.gnucash"))))

(deftest trace-an-import-that-halts
  (with-context gnucash-context
    (let [og-put entities/put]
      (with-redefs [entities/put (fn [x & args]
                                   (if (util/entity-type? x :commodity)
                                     (throw (ex-info "Induced error" {}))
                                     (apply og-put x args)))]
        (assert-failed-import (capture-import)
                              "fatal"
                              "An error occurred while trying to save record of type \"commodity\": Induced error")))))

(deftest trace-an-import-whose-reconciliations-fail
  (with-context gnucash-context
    (let [og-put entities/put]
      (with-redefs [entities/put (fn [x & args]
                                   (if (finalizing-reconciliation? x)
                                     (throw (Error. "Induced error"))
                                     (apply og-put x args)))]
        (let [{:keys [spans] :as captured} (capture-import)]
          (assert-failed-import captured
                                "reconciliation_failed"
                                "reconciliation_failed")
          (is (= :error (get-in spans ["import/reconciliations" :status]))
              "The reconciliations span reports the failure"))))))

(def ^:private include-children-context
  (conj base-context
        #:image{:content (-> "fixtures/include_children_reconciliation.gnucash"
                             io/input-stream
                             read-bytes)
                :user "john@doe.com"
                :content-type "application/gnucash"
                :original-filename "include_children_reconciliation.gnucash"}
        #:import{:entity-name "Personal"
                 :user "john@doe.com"
                 :images ["include_children_reconciliation.gnucash"]}))

(deftest import-a-reconciliation-that-includes-children
  (with-context include-children-context
    (let [{:keys [entity notifications]} (execute-import (find-import "Personal"))]
      (is (empty? notifications) "No errors or warnings are reported")
      (is (seq-of-maps-like? [#:reconciliation{:account (util/->entity-ref (entities/find-by {:account/name "Savings"}))
                                               :status :completed
                                               :end-of-period (t/local-date 2015 1 15)
                                               :balance 800M}]
                             (entities/select
                               {:account/entity entity}
                               :entity-type :reconciliation))
          "The parent account's reconciliation is completed with the child account's items"))))

(def ^:private edn-context
  (conj base-context
        #:image{:content (-> "fixtures/sample_0.edn.gz"
                             io/input-stream
                             read-bytes)
                :user "john@doe.com"
                :content-type "application/edn"
                :original-filename "sample_0.edn.gz"}
        #:image{:content (-> "fixtures/sample_1.edn.gz"
                             io/input-stream
                             read-bytes)
                :user "john@doe.com"
                :content-type "application/edn"
                :original-filename "sample_1.edn.gz"}
        #:import{:entity-name "Personal"
                 :user "john@doe.com"
                 :images ["sample_0.edn.gz" "sample_1.edn.gz"]
                 :options {:lt-capital-gains-account "Investment/Long-Term Gains"}}))

(deftest import-a-simple-edn-file
  (with-context edn-context
    (test-import)))

(deftest a-time-zone-is-not-the-path-to-an-account
  (with-context edn-context
    (let [{:keys [entity]} (-> (find-import "Personal")
                               (assoc-in [:import/options :time-zone] "Checking")
                               execute-import)]
      (is entity "The import succeeds")
      (is (not (contains? (:entity/settings entity) :settings/time-zone))
          "An account with the name of the time zone isn't added to the settings"))))

(def ^:private ext-context
  (conj base-context
        #:image{:content (-> "fixtures/sample_with_commodities_ext.gnucash"
                             io/input-stream
                             read-bytes)
                :user "john@doe.com"
                :content-type "application/gnucash"
                :original-filename "sample_with_commodities_ext.gnucash"}
        #:import{:entity-name "Personal"
                 :user "john@doe.com"
                 :images ["sample_with_commodities_ext.gnucash"]
                 :options {:lt-capital-gains-account "Investment/Long-Term Gains"
                           :st-capital-gains-account "Investment/Short-Term Gains"
                           :lt-capital-loss-account "Investment/Long-Term Losses"
                           :st-capital-loss-account "Investment/Short-Term Losses"}}))

(defn- gnucash-budget-sample []
  (with-open [input (io/input-stream "fixtures/budget_sample.gnucash")]
    (read-bytes input)))

(def import-budget-context
  (conj base-context
        #:image{:content (gnucash-budget-sample)
                :user "john@doe.com"
                :content-type "application/gnucash"
                :original-filename "budget_sample.gnucash"}
        #:import{:entity-name "Personal"
                 :user "john@doe.com"
                 :images ["budget_sample.gnucash"]}))

(deftest import-a-budget
  (with-context import-budget-context
    (let [imp (find-import "Personal")
          {:keys [entity wait-chan]} (import-data imp)]
      (a/alts!! [wait-chan (a/timeout 5000)])
      (let [retrieved (entities/select {:budget/entity entity}
                                       :include #{:budget/items})]
        (is (seq-of-maps-like? [#:budget{:name "2017"
                                         :entity (util/->entity-ref entity)
                                         :period [12 :month]
                                         :start-date (t/local-date 2017 1 1)
                                         :end-date (t/local-date 2017 12 31)}]
                               retrieved)
            "The budget can be retrieved")
        (is (= #{#:budget-item{:account (account-ref "Salary")
                               :periods (repeat 12 1000M)}
                 #:budget-item{:account (account-ref "Bonus")
                               :periods  [0M 0M 0M 0M 0M 0M 0M 0M 0M 0M 0M 800M]}
                 #:budget-item{:account (account-ref "Groceries")
                               :periods [200M 200M 250M
                                         250M 275M 275M
                                         200M 200M 250M
                                         250M 275M 275M]}}
               (->> (:budget/items (first retrieved))
                    (map #(select-keys % [:budget-item/account
                                          :budget-item/periods]))
                    set))
            "The retrieved budget has the same items as the imported file")))))

(defn- gnucash-commodities-sample []
  (with-open [input (io/input-stream "fixtures/sample_with_commodities.gnucash")]
    (read-bytes input)))

(def ^:private commodities-context
  (conj base-context
        #:image{:content (gnucash-commodities-sample)
                :user "john@doe.com"
                :content-type "application/gnucash"
                :original-filename "sample_with_commodities.gnucash"}
        #:import{:entity-name "Personal"
                 :user "john@doe.com"
                 :images ["sample_with_commodities.gnucash"]}))

(deftest import-commodities
  (with-context commodities-context
    (let [imp (find-import "Personal")
          {:keys [wait-chan]} (import-data imp)
          [{:keys [notifications]}] (a/alts!! [wait-chan (a/timeout 5000)])]
      (is (empty? notifications) "No errors or warnings are reported")
      (is (seq-of-maps-like? [#:lot{:purchase-date (t/local-date 2015 1 17)
                                    :shares-purchased 100M
                                    :shares-owned 100M
                                    :purchase-price 10M}]
                             (lots/select #:lot{:account (account-ref "401k")}))
          "The lots can be retrieved")
      (is (seq-of-maps-like? [#:price{:trade-date (t/local-date 2015 1 17)
                                      :value 10M}
                              #:price{:trade-date (t/local-date 2015 1 30)
                                      :value 12M}]
                             (entities/select
                               {:price/trade-date [:between>
                                                   (t/local-date 2015 1 1)
                                                   (t/local-date 2016 1 1)]
                                :commodity/symbol "AAPL"}
                               :entity-type :price
                               :sort [[:price/trade-date :asc]]))
          "The prices can be retrieved"))))

(def ^:private symbol-collision-context
  (conj base-context
        #:image{:content (with-open [input (io/input-stream "fixtures/commodity_symbol_collision.gnucash")]
                           (read-bytes input))
                :user "john@doe.com"
                :content-type "application/gnucash"
                :original-filename "commodity_symbol_collision.gnucash"}
        #:import{:entity-name "Personal"
                 :user "john@doe.com"
                 :images ["commodity_symbol_collision.gnucash"]}))

(deftest import-commodities-that-share-a-symbol
  (with-context symbol-collision-context
    (let [{:keys [entity wait-chan]} (import-data (find-import "Personal"))
          [{:keys [notifications]}] (a/alts!! [wait-chan (a/timeout 5000)])
          commodity (fn [commodity-name]
                      (entities/find-by #:commodity{:name commodity-name
                                                    :entity entity}))
          bitcoin (commodity "Bitcoin")
          mini (commodity "Grayscale Bitcoin Mini")
          account-commodity (fn [account-name]
                              (:account/commodity
                                (entities/find-by #:account{:name account-name
                                                            :entity entity})))
          price-values (fn [c]
                         (map :price/value
                              (entities/select
                                #:price{:commodity c
                                        :trade-date [:between>
                                                     (t/local-date 2015 1 1)
                                                     (t/local-date 2016 1 1)]})))]
      (is (empty? notifications) "No errors or warnings are reported")
      (is (= (:id bitcoin)
             (:id (account-commodity "Bitcoin")))
          "The crypto account is linked to the crypto commodity")
      (is (= (:id mini)
             (:id (account-commodity "Grayscale Bitcoin Mini")))
          "The exchange-listed account is linked to the exchange-listed commodity")
      (is (= [250M] (price-values bitcoin))
          "The crypto price is linked to the crypto commodity")
      (is (= [30M] (price-values mini))
          "The exchange-listed price is linked to the exchange-listed commodity"))))

(def ^:private ambiguous-commodity-context
  (conj base-context
        #:image{:content (-> "fixtures/ambiguous_commodity.edn.gz"
                             io/input-stream
                             read-bytes)
                :user "john@doe.com"
                :content-type "application/edn"
                :original-filename "ambiguous_commodity.edn.gz"}
        #:import{:entity-name "Personal"
                 :user "john@doe.com"
                 :images ["ambiguous_commodity.edn.gz"]}))

(deftest halt-when-a-commodity-reference-is-ambiguous
  (with-context ambiguous-commodity-context
    (let [{:keys [entity wait-chan]} (import-data (find-import "Personal"))
          [{:keys [notifications]}] (a/alts!! [wait-chan (a/timeout 5000)])]
      (is (seq-of-maps-like? [{:notification/severity :fatal
                               :notification/message "An error occurred while trying to save record of type \"account\": The commodity \"BTC\" is ambiguous; 2 commodities have that symbol"}]
                             notifications)
          "A fatal error is reported")
      (is (nil? (entities/find-by #:account{:name "Bitcoin"
                                            :entity entity}))
          "The account is not imported"))))

(deftest import-commodities-with-extended-actions
  (with-context ext-context
    (let [{:keys [entity notifications wait-chan]} (import-data (find-import "Personal"))
          _ (a/alts!! [wait-chan (a/timeout 5000)])
          four-oh-one-k (entities/find-by {:account/name "401k"
                                           :account/entity entity})
          four-k-aapl (entities/find-by {:account/parent four-oh-one-k
                                         :account/name "Apple, Inc"})
          ira (entities/find-by {:account/name "IRA"
                                 :account/entity entity})
          ira-aapl (entities/find-by #:account{:parent ira
                                               :name "Apple, Inc."})
          aapl (entities/find-by {:commodity/symbol "AAPL"
                                  :commodity/entity entity})]

      (is entity "The entity is returned")
      (is (empty? notifications) "No errors or warnings are reported")

      (testing "commodities"
        (is (comparable?
              #:commodity{:symbol "AAPL"
                          :name "Apple, Inc."
                          :price-config #:price-config{:enabled true}
                          :price-date-range [(t/local-date 2015 1 17)
                                             (t/local-date 2015 5 1)]}
              (entities/find-by {:commodity/symbol "AAPL"}))
            "The traded commodity is created"))

      (testing "transaction items"
        ; 401k
        (is (= [{:transaction-item/action :debit ; initial deposit
                 :transaction-item/quantity 1000M
                 :transaction-item/index 0
                 :transaction-item/balance 1000M}
                {:transaction-item/action :credit ; purchase shares of AAPL
                 :transaction-item/quantity 1000M
                 :transaction-item/index 1
                 :transaction-item/balance 0M}]
               (map #(select-keys % [:transaction-item/action
                                     :transaction-item/index
                                     :transaction-item/quantity
                                     :transaction-item/balance])
                    (entities/select
                      {:transaction-item/account four-oh-one-k}
                      :sort [[:transaction-item/index :asc]])))
            "The 401k account items are created")

        ; AAPL in 401k
        (is (= [{:transaction-item/action :debit ; purchase 100 shares of AAPL
                 :transaction-item/quantity 100M
                 :transaction-item/index 0
                 :transaction-item/balance 100M}
                {:transaction-item/action :credit ; transfer 100 shares to IRA
                 :transaction-item/quantity 100M
                 :transaction-item/index 1
                 :transaction-item/balance 0M}]
               (map #(select-keys % [:transaction-item/action
                                     :transaction-item/index
                                     :transaction-item/quantity
                                     :transaction-item/balance])
                    (entities/select
                      {:transaction-item/account four-k-aapl}
                      :sort [[:transaction-item/index :asc]])))
            "The 401k AAPL account items are created")

        ; IRA
        (is (= [{:transaction-item/action :debit ; cash in lieu for the split
                 :transaction-item/quantity 1M
                 :transaction-item/index 0
                 :transaction-item/balance 1M}
                {:transaction-item/action :debit ; proceeds from sale of AAPL
                 :transaction-item/quantity 590M
                 :transaction-item/index 1
                 :transaction-item/balance 591M}]
               (map #(select-keys % [:transaction-item/action
                                     :transaction-item/index
                                     :transaction-item/quantity
                                     :transaction-item/balance])
                    (entities/select
                      {:transaction-item/account ira}
                      :sort [[:transaction-item/index :asc]])))
            "The IRA account items are created")

        ; AAPL in IRA
        (is (seq-of-maps-like?
              [{:transaction/transaction-date (t/local-date 2015 3 2)
                :transaction/description "Transfer 100.000000 shares of AAPL"
                :transaction-item/action :debit
                :transaction-item/quantity 200M
                :transaction-item/index 0
                :transaction-item/balance 200M}
               {:transaction/transaction-date (t/local-date 2015 5 1)
                :transaction/description "Sell 100.000 shares of AAPL at 6.000 for 102.500 short-term gain"
                :transaction-item/action :credit
                :transaction-item/quantity 100M
                :transaction-item/index 1
                :transaction-item/balance 100M}]
              (entities/select
                {:transaction-item/account ira-aapl}
                :sort [[:transaction-item/index :asc]]
                :select-also [:transaction/transaction-date
                              :transaction/description]))
            "The IRA AAPL account items are created"))

      (testing "lots"
        (is (seq-of-maps-like?
              [#:lot{:purchase-date (t/local-date 2015 1 17)
                     :shares-purchased 200M
                     :shares-owned 100M ; split 2 for 1, then sold 100
                     :purchase-price 4.975M ; 100 shares at $9.95/share
                     :commodity (util/->entity-ref aapl)
                     :account (util/->entity-ref ira)}]
              (lots/select {:lot/commodity aapl}))
            "The shares lost due to reverse split are subtracted from the lot"))

      (testing "lot notes"
        (let [lot (first (lots/select {:lot/commodity aapl}))]
          (is (seq-of-maps-like?
                [#:lot-note{:transaction-date (t/local-date 2015 4 1)
                            :memo "2 for 1 split"
                            :lots [{:id (:id lot)}]}]
                (entities/select #:lot-note{:memo "2 for 1 split"}))
              "A single lot-note is created for all lots affected by the split")))

      (testing "accounts"
        (is (system-tagged? ira :trading)
            "The IRA account is tagged as a trading account")
        (is (system-tagged? four-oh-one-k :trading)
            "The 401k account is tagged as a trading account")
        (is (= 0M (:account/quantity four-oh-one-k))
            "All shares have been transferred out of 401k")
        (is (= 591M (:account/quantity ira))
            "The IRA quantity reflects the sale proceeds and cash in lieu"))

      (testing "investment expense transactions"
        (let [inv-exp (entities/find-by #:account{:name "Investment Expenses"
                                                  :entity entity})]
          (is (seq-of-maps-like?
                [{:transaction/transaction-date (t/local-date 2015 1 17)
                  :transaction/description "Purchase 100.000 shares of AAPL at 9.950"
                  :transaction-item/quantity 5M
                  :transaction-item/balance 5M
                  :transaction-item/action :debit}
                 {:transaction/transaction-date (t/local-date 2015 5 1)
                  :transaction/description "Sell 100.000 shares of AAPL at 6.000 for 102.500 short-term gain"
                  :transaction-item/quantity 10M
                  :transaction-item/balance 15M
                  :transaction-item/action :debit}]
                (entities/select
                  {:transaction-item/account inv-exp}
                  :sort [:transaction/transaction-date]
                  :select-also [:transaction/transaction-date
                                :transaction/description]))
              "The Investment Expenses account receives items for the fees charged on trading actions"))))))

(def ^:private sched-context
  (conj base-context
        #:image{:content (-> "fixtures/scheduled_transactions.gnucash"
                             io/input-stream
                             read-bytes)
                :user "john@doe.com"
                :content-type "application/gnucash"
                :original-filename "scheduled_transactions.gnucash"}
        #:import{:entity-name "Personal"
                 :user "john@doe.com"
                 :images ["scheduled_transactions.gnucash"]}))

(deftest import-scheduled-transactions
  (with-context sched-context
    (let [imp (find-import "Personal")
          {:keys [entity notifications]} (execute-import imp)
          retrieved (entities/select #:scheduled-transaction{:entity entity})]
      (is (empty? notifications) "No errors or warnings are reported")
      (is (seq-of-maps-like?
            [#:scheduled-transaction{:entity (util/->entity-ref entity)
                                     :description "Paycheck"
                                     :start-date (t/local-date 2016 1 15)
                                     :end-date (t/local-date 2018 12 31)
                                     :enabled true
                                     :date-spec {:days #{:friday}}
                                     :period [2 :week]}]
            retrieved)
          "The scheduled transactions are available after import.")
      (is (seq-of-maps-like? [#:scheduled-transaction-item{:action :debit
                                                           :account (account-ref "Checking")
                                                           :quantity 1000M}
                              #:scheduled-transaction-item{:action :credit
                                                           :account (account-ref "Salary")
                                                           :quantity 1000M}]
                             (:scheduled-transaction/items (first retrieved)))
          "The scheduled transaction items can be retrieved after import."))))
