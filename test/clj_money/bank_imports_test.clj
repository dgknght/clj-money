(ns clj-money.bank-imports-test
  (:require [clojure.test :refer [is testing]]
            [java-time.api :as t]
            [dgknght.app-lib.test-assertions]
            [clj-money.test-helpers :refer [dbtest]]
            [clj-money.test-context :refer [with-context
                                            find-entity
                                            find-account]]
            [clj-money.util :as util]
            [clj-money.entities :as ents]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.ingestion :as ing]
            [clj-money.bank-imports :as imports]))

(def ^:private ctx
  [#:user{:email "john@doe.com"
          :first-name "John"
          :last-name "Doe"
          :password "Please001!"
          :roles #{:user}}
   #:entity{:name "Personal"
            :user "john@doe.com"}
   #:commodity{:name "US Dollar"
               :type :currency
               :symbol "USD"
               :entity "Personal"}
   #:account{:name "Checking"
             :type :asset
             :entity "Personal"}
   #:account{:name "Credit Card"
             :type :liability
             :entity "Personal"}
   #:account{:name "Salary"
             :type :income
             :entity "Personal"}
   #:account{:name "Groceries"
             :type :expense
             :entity "Personal"}
   #:account{:name "Dining"
             :type :expense
             :entity "Personal"}
   #:account{:name "Uncategorized"
             :type :expense
             :entity "Personal"}
   #:transaction{:description "Kroger #123"
                 :entity "Personal"
                 :transaction-date (t/local-date 2026 12 1)
                 :quantity 50M
                 :debit-account "Groceries"
                 :credit-account "Checking"}
   #:transaction{:description "BLUE BOTTLE COFFEE #12"
                 :entity "Personal"
                 :transaction-date (t/local-date 2026 11 15)
                 :quantity 6M
                 :debit-account "Dining"
                 :credit-account "Checking"}])

(defn- rule
  [pattern account-name]
  #:payee-rule{:pattern pattern
               :account (util/->entity-ref (find-account account-name))})

(defn- set-rules
  [& rules]
  (ents/put (assoc-in (find-entity "Personal")
                      [:entity/settings :settings/payee-rules]
                      (vec rules))))

(defn- row
  [day amount description & {:as more}]
  (merge {:transaction-date (t/local-date 2026 12 day)
          :amount amount
          :description description}
         more))

(defn- summarize
  "Returns each row's description, status, the name of its other account
  and the step that chose it"
  [rows]
  (mapv (fn [{:keys [description status account categorized-by]}]
          [description
           status
           (some-> account ents/find :account/name)
           categorized-by])
        rows))

(dbtest plan-an-import
  (with-context ctx
    (set-rules (rule "KROGER*" "Groceries")
               (rule "*pizza*" "Dining")
               (rule "MYST*" "Checking")) ; the account itself, ignored
    (let [checking (find-account "Checking")
          rows [(row 1 -50M "KROGER #123 ")
                (row 1 -50M "Kroger #123")
                (row 3 -20M "Pizza Palace")
                (row 4 -15M "MYSTERY")
                (row 5 0M "Statement memo")]]
      (testing "without a fallback account"
        (is (= [["KROGER #123 " :duplicate nil nil]
                ["Kroger #123" :new "Groceries" :rule]
                ["Pizza Palace" :new "Dining" :rule]
                ["MYSTERY" :uncategorized nil nil]]
               (summarize (imports/plan checking rows)))
            "Duplicates are found, each existing transaction matching one row, rules choose the other account, and rows with no amount are left out"))
      (testing "with a fallback account"
        (is (= ["MYSTERY" :new "Uncategorized" :fallback]
               (last (summarize (imports/plan checking
                                              rows
                                              :fallback-account (find-account "Uncategorized")))))
            "A row no rule matches goes to the fallback account")))))

(dbtest a-duplicate-refers-to-the-existing-transaction
  (with-context ctx
    (let [existing (ents/find-by {:transaction/description "Kroger #123"})
          [planned] (imports/plan (find-account "Checking")
                                  [(row 1 -50M "Kroger #123")])]
      (is (util/id= existing (:transaction planned))))))

(dbtest import-and-plan-again
  (with-context ctx
    (set-rules (rule "PAYROLL*" "Salary"))
    (let [checking (find-account "Checking")
          paycheck (row 6 1000M "PAYROLL ACME" :fit-id "F1")
          [planned] (imports/plan checking [paycheck])
          trx (ents/put (imports/make-trx planned checking))]
      (is (comparable? #:transaction{:source :bank-import
                                     :description "PAYROLL ACME"
                                     :transaction-date (t/local-date 2026 12 6)}
                       trx)
          "The transaction is created from the row")
      (is (nil? (:transaction/review-status trx))
          "A transaction categorized by a rule isn't pending review")
      (testing "the same file again"
        (is (= [:duplicate :new]
               (map :status
                    (imports/plan checking
                                  [(assoc paycheck :transaction-date (t/local-date 2026 12 8))
                                   (assoc paycheck :fit-id "F2")])))
            "A row with the stored FITID is a duplicate, even on another date, and one with another FITID isn't, even with the same details")))))

(dbtest make-a-transaction
  (with-context ctx
    (let [checking (find-account "Checking")
          card (find-account "Credit Card")
          uncategorized (find-account "Uncategorized")
          side (fn [trx account]
                 (->> (:transaction/items trx)
                      (filter #(util/id= account (:transaction-item/account %)))
                      (map (juxt :transaction-item/action
                                 :transaction-item/quantity
                                 :transaction-item/fit-id))
                      first))]
      (testing "money out of a bank account, by the fallback account"
        (let [trx (ents/put (imports/make-trx {:transaction-date (t/local-date 2026 12 7)
                                               :amount -12.34M
                                               :description "MYSTERY"
                                               :fit-id "X1"
                                               :status :new
                                               :account (util/->entity-ref uncategorized)
                                               :categorized-by :fallback}
                                              checking))]
          (is (= [:credit 12.34M "X1"] (side trx checking))
              "The bank account is credited, with the FITID")
          (is (= [:debit 12.34M nil] (side trx uncategorized)))
          (is (= :pending (:transaction/review-status trx))
              "A transaction no rule categorized is pending review")))
      (testing "categorized by an earlier transaction or the model"
        (doseq [categorized-by [:history :model]]
          (is (= :pending
                 (:transaction/review-status
                   (imports/make-trx {:transaction-date (t/local-date 2026 12 7)
                                      :amount -5M
                                      :description "Coffee"
                                      :status :new
                                      :account (util/->entity-ref (find-account "Dining"))
                                      :categorized-by categorized-by}
                                     checking)))
              (str "A transaction categorized by " (name categorized-by) " is pending review"))))
      (testing "a charge on a credit card"
        (let [trx (imports/make-trx {:transaction-date (t/local-date 2026 12 7)
                                     :amount -25M
                                     :description "Pizza Palace"
                                     :status :new
                                     :account (util/->entity-ref (find-account "Dining"))
                                     :categorized-by :rule}
                                    card)]
          (is (= [:credit 25M nil] (side trx card))
              "The card is credited, increasing its balance")))
      (testing "a payment to a credit card"
        (let [trx (imports/make-trx {:transaction-date (t/local-date 2026 12 7)
                                     :amount 100M
                                     :description "Payment"
                                     :status :new
                                     :account (util/->entity-ref checking)
                                     :categorized-by :rule}
                                    card)]
          (is (= [:debit 100M nil] (side trx card))
              "The card is debited, decreasing its balance"))))))

(dbtest categorize-by-an-earlier-transaction
  (with-context ctx
    (let [checking (find-account "Checking")
          earlier (ents/find-by {:transaction/description "BLUE BOTTLE COFFEE #12"})
          ; a guess the user hasn't reviewed isn't a precedent
          _ (ents/put (imports/make-trx {:transaction-date (t/local-date 2026 11 20)
                                         :amount -8M
                                         :description "CORNER STORE 0042"
                                         :status :new
                                         :account (util/->entity-ref (find-account "Groceries"))
                                         :categorized-by :model}
                                        checking))
          [coffee store] (imports/plan checking
                                       [(row 3 -5M "Blue Bottle Coffee #47")
                                        (row 4 -9M "CORNER STORE 0042")])]
      (is (= ["Blue Bottle Coffee #47" :new "Dining" :history]
             (first (summarize [coffee])))
          "The other account of the most similar earlier transaction is used, ignoring store numbers")
      (is (util/id= earlier (:precedent coffee))
          "The earlier transaction is given")
      (is (= :uncategorized (:status store))
          "A transaction pending review isn't used")
      (testing "a rule comes first"
        (set-rules (rule "BLUE BOTTLE*" "Groceries"))
        (is (= [["Blue Bottle Coffee #47" :new "Groceries" :rule]]
               (summarize (imports/plan checking [(row 3 -5M "Blue Bottle Coffee #47")]))))))))

(defn- categorizer
  "Returns a categorizer that records the transactions it's sent and
  answers with the given function of them"
  [sent answer]
  (reify ing/TransactionCategorizer
    (categorize-transactions [_ transactions _entity opts]
      (swap! sent conj [transactions opts])
      (answer transactions))))

(dbtest categorize-with-a-model
  (with-context ctx
    (set-rules (rule "*pizza*" "Dining"))
    (let [checking (find-account "Checking")
          sent (atom [])
          answers {"ACME PAYROLL" "Salary"
                   "UNKNOWN 1" "No Such Account"
                   "UNKNOWN 2" "Checking"}
          rows [(row 2 -20M "Pizza Palace")
                (row 3 1000M "ACME PAYROLL")
                (row 3 -5M "Blue Bottle Coffee #47")
                (row 4 -15M "UNKNOWN 1")
                (row 5 -15M "UNKNOWN 2")]
          plan (imports/plan checking
                             rows
                             :fallback-account (find-account "Uncategorized")
                             :categorizer (categorizer
                                            sent
                                            (fn [trxs]
                                              {:transactions
                                               (mapv (fn [{:keys [index description]}]
                                                       {:index index
                                                        :category (answers description)})
                                                     trxs)})))]
      (is (= [["Pizza Palace" :new "Dining" :rule]
              ["ACME PAYROLL" :new "Salary" :model]
              ["Blue Bottle Coffee #47" :new "Dining" :history]
              ["UNKNOWN 1" :new "Uncategorized" :fallback]
              ["UNKNOWN 2" :new "Uncategorized" :fallback]]
             (summarize plan))
          "The model's suggestion follows the rules and history, and the fallback account takes what it can't place")
      (let [[[trxs opts]] @sent]
        (is (= [{:index 1
                 :transaction-date (t/local-date 2026 12 3)
                 :description "ACME PAYROLL"
                 :amount 1000M}
                {:index 3
                 :transaction-date (t/local-date 2026 12 4)
                 :description "UNKNOWN 1"
                 :amount -15M}
                {:index 4
                 :transaction-date (t/local-date 2026 12 5)
                 :description "UNKNOWN 2"
                 :amount -15M}]
               trxs)
            "Only the transactions a rule or an earlier transaction didn't place are sent")
        (is (some #{"Salary"} (get-in opts [:account-options :category-accounts]))
            "The account options are sent")))))

(dbtest a-failed-model-is-skipped
  (with-context ctx
    (is (= [["ACME PAYROLL" :new "Uncategorized" :fallback]]
           (summarize (imports/plan (find-account "Checking")
                                    [(row 3 1000M "ACME PAYROLL")]
                                    :fallback-account (find-account "Uncategorized")
                                    :categorizer (categorizer (atom [])
                                                              (fn [_]
                                                                (throw (ex-info "Model unavailable" {}))))))))))
