(ns clj-money.api.bank-imports-test
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.java.io :as io]
            [java-time.api :as t]
            [ring.mock.request :as req]
            [dgknght.app-lib.web :refer [path]]
            [dgknght.app-lib.test-assertions]
            [dgknght.app-lib.test]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.util :as util]
            [clj-money.ingestion :as ing]
            [clj-money.test-helpers :refer [reset-db]]
            [clj-money.api.test-helper :refer [add-auth
                                               parse-body
                                               request
                                               build-multipart-request]]
            [clj-money.test-context :refer [with-context
                                            basic-context
                                            find-user
                                            find-entity
                                            find-account]]
            [clj-money.entities :as entities]
            [clj-money.web.test-handler :refer [build-app]]))

(use-fixtures :each reset-db)

(def ^:private ctx
  (conj basic-context
        #:account{:name "Uncategorized"
                  :entity "Personal"
                  :type :expense}
        #:transaction{:transaction-date (t/local-date 2026 11 15)
                      :entity "Personal"
                      :description "ACME PAYROLL"
                      :quantity 1000M
                      :debit-account "Checking"
                      :credit-account "Salary"}))

(defn- set-rules
  []
  (entities/put (assoc-in (find-entity "Personal")
                          [:entity/settings :settings/payee-rules]
                          [#:payee-rule{:pattern "KROGER*"
                                        :account (util/->entity-ref (find-account "Groceries"))}])))

(defn- categorizer
  "Returns a categorizer that suggests the account for each transaction"
  [category]
  (reify ing/TransactionCategorizer
    (categorize-transactions [_ transactions _entity _opts]
      {:transactions (mapv #(hash-map :index (:index %) :category category)
                           transactions)})
    ing/Closeable
    (close [_])))

(defn- await-completion
  "Waits for the import to be planned, returning it as last retrieved"
  [{:keys [id]}]
  (loop [n 0]
    (let [bank-import (entities/find id)]
      (if (or (#{:ready :failed} (:bank-import/status bank-import))
              (<= 100 n))
        bank-import
        (do (Thread/sleep 100)
            (recur (inc n)))))))

(defn- create-import
  [email & {:keys [file account categorizer params]
            :or {file (io/file "fixtures/bank_files/checking.qfx")}}]
  (let [account (or account (find-account "Checking"))
        response (-> (req/request :post (path :api
                                              :accounts
                                              (:id account)
                                              :bank-imports))
                     (merge (build-multipart-request
                              (merge {:file {:file file
                                             :content-type "application/octet-stream"}}
                                     params)))
                     (add-auth (find-user email))
                     (req/header "Accept" "application/edn")
                     ((build-app (cond-> {}
                                   categorizer (assoc :transaction-categorizer categorizer))))
                     parse-body)]
    [response
     (when (= 201 (:status response))
       (await-completion (:parsed-body response)))]))

(defn- summarize
  [plan]
  (mapv (juxt :description
              :status
              (comp :account/name entities/find :account)
              :categorized-by)
        plan))

(deftest a-user-can-plan-an-import-into-his-account
  (with-context ctx
    (set-rules)
    (let [[{:as response :keys [parsed-body]} retrieved]
          (create-import "john@doe.com" :categorizer (categorizer "Rent"))]
      (is (http-created? response))
      (is (comparable? #:bank-import{:status :pending
                                     :account (util/->entity-ref (find-account "Checking"))}
                       parsed-body)
          "The response is the new import, waiting to be planned")
      (is (= :ready (:bank-import/status retrieved))
          "The import is planned in the background")
      (is (= [["KROGER #123" :new "Groceries" :rule]
              ["ACME PAYROLL" :new "Salary" :history]
              ["MYSTERY SHOP" :new "Rent" :model]]
             (summarize (:bank-import/plan retrieved)))
          "Each transaction is categorized by a rule, an earlier transaction or the model"))))

(deftest a-fallback-account-takes-what-nothing-else-places
  (with-context ctx
    (let [[_ retrieved] (create-import "john@doe.com"
                                       :params {:fallback-account-id (str (:id (find-account "Uncategorized")))})]
      (is (= [["KROGER #123" :new "Uncategorized" :fallback]
              ["ACME PAYROLL" :new "Salary" :history]
              ["MYSTERY SHOP" :new "Uncategorized" :fallback]]
             (summarize (:bank-import/plan retrieved)))
          "Without rules or a model, the fallback account is used"))))

(deftest a-file-that-cant-be-read-is-refused
  (with-context ctx
    (let [file (doto (java.io.File/createTempFile "download" ".csv")
                 .deleteOnExit
                 (spit "Foo,Bar\n1,2\n"))
          [response] (create-import "john@doe.com" :file file)]
      (is (= 422 (:status response)))
      (is (string? (get-in response [:parsed-body :message]))
          "The response says why")
      (is (empty? (entities/select {:bank-import/account (find-account "Checking")}))
          "No import is created"))))

(deftest a-user-cannot-import-into-anothers-account
  (with-context ctx
    (let [[response] (create-import "jane@doe.com")]
      (is (http-not-found? response))
      (is (empty? (entities/select {:bank-import/account (find-account "Checking")}))))))

(defn- get-import
  [{:keys [id]} email]
  (-> (request :get (path :api :bank-imports id)
               :user (find-user email))
      ((build-app {}))
      parse-body))

(deftest only-the-owner-can-see-an-import
  (with-context ctx
    (let [[_ bank-import] (create-import "john@doe.com")]
      (is (http-success? (get-import bank-import "john@doe.com")))
      (is (http-not-found? (get-import bank-import "jane@doe.com"))))))

(defn- post-import
  [{:keys [id]} email & [changes]]
  (-> (request :post (path :api :bank-imports id :post)
               :body (cond-> {}
                       changes (assoc :changes changes))
               :user (find-user email))
      ((build-app {}))
      parse-body))

(defn- posted-transaction
  [row]
  (entities/find (:transaction row)))

(deftest a-user-can-post-an-import
  (with-context ctx
    (set-rules)
    (let [[_ planned] (create-import "john@doe.com" :categorizer (categorizer "Rent"))
          {:as response :keys [parsed-body]}
          (post-import planned
                       "john@doe.com"
                       [{:index 0 :skip? true}
                        {:index 2 :account (util/->entity-ref (find-account "Groceries"))}])
          [kroger payroll mystery] (:bank-import/plan parsed-body)]
      (is (http-success? response))
      (is (= :posted (:bank-import/status parsed-body)))
      (is (= :skipped (:status kroger))
          "A skipped transaction isn't posted")
      (is (comparable? #:transaction{:description "ACME PAYROLL"
                                     :source :bank-import
                                     :review-status :pending}
                       (posted-transaction payroll))
          "A transaction categorized by history is pending review")
      (let [trx (posted-transaction mystery)]
        (is (nil? (:transaction/review-status trx))
            "A transaction the user categorized isn't pending review")
        (is (some #(util/id= (find-account "Groceries") (:transaction-item/account %))
                  (:transaction/items trx))
            "The account the user chose is used"))
      (testing "posting again"
        (let [response (post-import planned "john@doe.com")]
          (is (= 422 (:status response))
              "A posted import can't be posted again"))))))

(deftest a-change-must-use-an-account-of-the-entity
  (with-context ctx
    (let [[_ planned] (create-import "john@doe.com")
          other (find-account "Sales")
          response (post-import planned
                                "john@doe.com"
                                [{:index 0 :account (util/->entity-ref other)}])]
      (is (not= "Personal" (:entity/name (entities/find (:account/entity other))))
          "The account belongs to another entity")
      (is (= 422 (:status response)))
      (is (= :ready (:bank-import/status (entities/find planned)))
          "Nothing is posted"))))

(deftest a-user-cannot-post-anothers-import
  (with-context ctx
    (let [[_ planned] (create-import "john@doe.com")]
      (is (http-not-found? (post-import planned "jane@doe.com")))
      (is (= :ready (:bank-import/status (entities/find planned)))))))

(deftest a-user-can-delete-an-import
  (with-context ctx
    (let [[_ planned] (create-import "john@doe.com")
          response (-> (request :delete (path :api :bank-imports (:id planned))
                                :user (find-user "john@doe.com"))
                       ((build-app {})))]
      (is (http-no-content? response))
      (is (nil? (entities/find (:id planned)))))))

(deftest an-import-can-be-read-as-json
  (with-context ctx
    (let [[_ planned] (create-import "john@doe.com")
          {:as response :keys [parsed-body]}
          (-> (request :get (path :api :bank-imports (:id planned))
                       :content-type "application/json"
                       :user (find-user "john@doe.com"))
              ((build-app {}))
              parse-body)]
      (is (http-success? response))
      (is (= ["KROGER #123" "ACME PAYROLL" "MYSTERY SHOP"]
             (map :description (:plan parsed-body)))
          "The plan's transactions are listed")
      (is (= "history" (get-in parsed-body [:plan 1 :categorizedBy]))
          "Keys are camel case and keywords are strings"))))
