(ns clj-money.accounts-test
  (:require #?(:clj [clojure.test :refer [deftest is are testing]]
               :cljs [cljs.test :refer [deftest is are testing async]])
            #?(:clj [clojure.pprint :refer [pprint]]
               :cljs [cljs.pprint :refer [pprint]])
            #?(:clj [java-time.api :as t]
               :cljs [cljs-time.core :as t])
            #?(:cljs [clojure.core.async :as a])
            [dgknght.app-lib.test-assertions]
            [clj-money.decimal :refer [d] :as dec]
            [clj-money.accounts :as accounts]))

(deftest create-criteria-from-one-account
  (is (= {:transaction/transaction-date [:between
                                         (t/local-date 2020 1 1)
                                         (t/local-date 2020 12 31)]
          :transaction-item/account {:id 101}}
         (accounts/->criteria
           {:id 101
            :account/transaction-date-range [(t/local-date 2020 1 1)
                                             (t/local-date 2020 12 31)]}))))

(deftest create-criteria-from-multiple-accounts
  (is (= {:transaction/transaction-date [:between
                                         (t/local-date 2020 1 1)
                                         (t/local-date 2020 2 29)]
          :transaction-item/account {:id [:in #{101 102}]}}
         (accounts/->>criteria
           [{:id 101
             :account/transaction-date-range [(t/local-date 2020 2 1)
                                              (t/local-date 2020 2 29)]}
            {:id 102
             :account/transaction-date-range [(t/local-date 2020 1 1)
                                              (t/local-date 2020 1 31)]}]))))

(deftest derive-an-item
  (testing "from a positive quantity"
    (let [quantity (d 10)]
      (is (= #:transaction-item{:quantity (d 10)
                                :action :debit
                                :account {:id 1}}
             (accounts/->transaction-item
               {:quantity quantity
                :account {:id 1 :account/type :asset}}))
          "The action is :debit for an asset account")
      (is (= #:transaction-item{:quantity (d 10)
                                :action :credit
                                :account {:id 1}}
             (accounts/->transaction-item
               {:quantity quantity
                :account {:id 1 :account/type :liability}}))
          "The action is :credit for a liability account")
      (is (= #:transaction-item{:quantity (d 10)
                                :action :credit
                                :account {:id 1}}
             (accounts/->transaction-item
               {:quantity quantity
                :account {:id 1 :account/type :equity}}))
          "The action is :credit for an equity account")
      (is (= #:transaction-item{:quantity (d 10)
                                :action :credit
                                :account {:id 1}}
             (accounts/->transaction-item
               {:quantity quantity
                :account {:id 1 :account/type :income}}))
          "The action is :credit for an income account")
      (is (= #:transaction-item{:quantity (d 10)
                                :action :debit
                                :account {:id 1}}
             (accounts/->transaction-item
               {:quantity quantity
                :account {:id 1 :account/type :expense}}))
          "The action is :debit for an expense account")))
  (testing "from a negative quantity"
    (let [quantity (d -10)]
      (is (= #:transaction-item{:quantity (d 10) :action :credit :account {:id 1}}
             (accounts/->transaction-item
               {:quantity quantity
                :account {:id 1 :account/type :asset}}))
          "The action is :credit for an asset account")
      (is (= #:transaction-item{:quantity (d 10) :action :debit :account {:id 1}}
             (accounts/->transaction-item
               {:quantity quantity
                :account {:id 1 :account/type :liability}}))
          "The action is :debit for a liability account")
      (is (= #:transaction-item{:quantity (d 10) :action :debit :account {:id 1}}
             (accounts/->transaction-item
               {:quantity quantity
                :account {:id 1 :account/type :equity}}))
          "The action is :debit for an equity account")
      (is (= #:transaction-item{:quantity (d 10) :action :debit :account {:id 1}}
             (accounts/->transaction-item
               {:quantity quantity
                :account {:id 1 :account/type :income}}))
          "The action is :debit for an income account")
      (is (= #:transaction-item{:quantity (d 10) :action :credit :account {:id 1}}
             (accounts/->transaction-item
               {:quantity quantity
                :account {:id 1 :account/type :expense}}))
          "The action is :credit for an expense account")))
  (testing "with only a quantity (no account)"
    (is (= {:transaction-item/quantity (d 10)
            :transaction-item/action :credit}
           (accounts/->transaction-item {:quantity (d 10)}))))
  (testing "with only an account (no quantity)"
    (is (= {:transaction-item/account {:id 1}
            :transaction-item/action :credit}
           (accounts/->transaction-item {:account {:id 1}})))))

(def ^:private flat-accounts
  [{:id :savings
    :account/type :asset
    :account/name "Savings"
    :account/value (d 1)}
   {:id :savings-car
    :account/parent {:id :savings}
    :account/type :asset
    :account/name "Car"
    :account/value (d 1000)}
   {:id :savings-reserve
    :account/parent {:id :savings}
    :account/type :asset
    :account/name "Reserve"
    :account/value  (d 2000)}])

(def ^:private nested-accounts
  [{:type :asset
    :accounts
    [{:id :savings
      :account/type :asset
      :account/name "Savings"
      :account/has-children? true
      :account/children-value (d 3000)
      :account/total-value (d 3001)
      :account/value (d 1)
      :account/children [{:id :savings-car
                          :account/parent {:id :savings}
                          :account/type :asset
                          :account/name "Car"
                          :account/value (d 1000)
                          :account/total-value (d 1000)}
                         {:id :savings-reserve
                          :account/parent {:id :savings}
                          :account/type :asset
                          :account/name "Reserve"
                          :account/value  (d 2000)
                          :account/total-value (d 2000)}]}]}
   {:type :liability :accounts []}
   {:type :equity :accounts []}
   {:type :income :accounts []}
   {:type :expense :accounts []}])

(deftest nest-accounts
  (is (= nested-accounts (accounts/nest flat-accounts))))

(deftest get-an-account-with-its-descendants
  (let [accts [{:id 1 :account/parent-ids []}
               {:id 2 :account/parent-ids [1]}
               {:id 3 :account/parent-ids [1 2]}
               {:id 4 :account/parent-ids []}
               {:id 5 :account/parent-ids [4]}]]
    (is (= [1 2 3]
           (map :id (accounts/with-descendants (first accts) accts)))
        "The children and grandchildren are included")
    (is (= [3]
           (map :id (accounts/with-descendants (nth accts 2) accts)))
        "An account without children is returned alone")))

(deftest check-for-a-user-tag
  (let [account {:account/user-tags #{:mandatory :retirement}}]
    (is (accounts/user-tagged? account :mandatory))
    (is (accounts/user-tagged? account #{:mandatory}))
    (is (accounts/user-tagged? account #{:retirement}))
    (is (accounts/user-tagged? account #{:mandatory :discretionary}))
    (is (not (accounts/user-tagged? account :discretionary)))
    (is (not (accounts/user-tagged? account #{:discretionary})))))

(deftest create-rebalancing-adjustments
  (let [accounts (->> [{:id :ira
                        :account/name "IRA"
                        :account/quantity (d 468931.04)
                        :account/total-value (d 468931.04)
                        :account/value (d 778.29)
                        :account/allocations {:gold (d 7.5)
                                              :stocks (d 30)
                                              :commodities (d 7.5)
                                              :int-term-bonds (d 15)
                                              :long-term-bonds (d 40)}}
                       {:id :gold
                        :account/name "Gold"
                        :account/value (d 34309.80)}
                       {:id :stocks
                        :account/name "Stocks"
                        :account/value (d 139853.78)}
                       {:id :commodities
                        :account/name "Commodities"
                        :account/value (d 38316.93)}
                       {:id :int-term-bonds
                        :account/name "Intermediate Term Bods"
                        :account/value (d 69167.10)}
                       {:id :long-term-bonds
                        :account/name "Long Term Bods"
                        :account/value (d 186505.13)}]
                      (map (juxt :id identity))
                      (into {}))
        adjustments (accounts/allocate (accounts :ira)
                                            accounts)]
    (is (= [[:commodities (d -3200)]
            [:gold (d 800)]
            [:int-term-bonds (d 1100)]
            [:long-term-bonds (d 700)] ; the largest target absorbs the rounding error
            [:stocks (d 600)]]
           (->> adjustments
                (sort-by (comp :id :account))
                (map (juxt (comp :id :account) :adj-value))))
        "The adjusted values are included in the return")
    (is (= [[:commodities (d 35111.45625) (d 38316.93) (d 0.0818)]
            [:gold (d 35111.45625) (d 34309.80) (d 0.0733)]
            [:int-term-bonds (d 70222.9125) (d 69167.10) (d 0.1477)]
            [:long-term-bonds (d 187261.10) (d 186505.13) (d 0.3984)]
            [:stocks (d 140445.825) (d 139853.78) (d 0.2987)]]
           (->> adjustments
                (sort-by (comp :id :account))
                (map (juxt (comp :id :account)
                           :target-value
                           :current-value
                           :current-percentage))))
        "The target and current values are based on the total less the parent's cash")
    (is (dec/zero? (->> adjustments
                    (map :adj-value)
                    (reduce dec/+ (d 0))))
        "The net change is zero")))

(deftest reallocate-for-withdrawal
  (let [accounts (->> [{:id :ira
                        :account/name "IRA"
                        :account/quantity (d 468931.04)
                        :account/total-value (d 468931.04)
                        :account/value (d 778.29)
                        :account/allocations {:gold (d 7.5)
                                              :stocks (d 30)
                                              :commodities (d 7.5)
                                              :int-term-bonds (d 15)
                                              :long-term-bonds (d 40)}}
                       {:id :gold
                        :account/name "Gold"
                        :account/value (d 34309.80)}
                       {:id :stocks
                        :account/name "Stocks"
                        :account/value (d 139853.78)}
                       {:id :commodities
                        :account/name "Commodities"
                        :account/value (d 38316.93)}
                       {:id :int-term-bonds
                        :account/name "Intermediate Term Bods"
                        :account/value (d 69167.10)}
                       {:id :long-term-bonds
                        :account/name "Long Term Bods"
                        :account/value (d 186505.13)}]
                      (map (juxt :id identity))
                      (into {}))
        withdrawal (d 10000)
        adjustments (accounts/allocate (accounts :ira) accounts :withdrawal withdrawal)]
    (is (= [[:commodities (d -4000)]
            [:gold (d 0)]
            [:int-term-bonds (d -400)]
            [:long-term-bonds (d -3200)]
            [:stocks (d -2400)]]
           (->> adjustments
                (sort-by (comp :id :account))
                (map (juxt (comp :id :account) :adj-value))))
        "The adjustment values are included in the return")
    (is (= [[:commodities (d 34361.45625) (d 38316.93) (d 0.0836)]
            [:gold (d 34361.45625) (d 34309.80) (d 0.0749)]
            [:int-term-bonds (d 68722.9125) (d 69167.10) (d 0.1510)]
            [:long-term-bonds (d 183261.10) (d 186505.13) (d 0.4071)]
            [:stocks (d 137445.825) (d 139853.78) (d 0.3053)]]
           (->> adjustments
                (sort-by (comp :id :account))
                (map (juxt (comp :id :account)
                           :target-value
                           :current-value
                           :current-percentage))))
        "The target and current values are based on the total less the parent's cash and the withdrawal")
    (is (= (dec/- (d 0) withdrawal)
           (->> adjustments
                (map :adj-value)
                (reduce dec/+)))
        "The net change is the amount of the withdrawal")))

(deftest reallocate-with-extra-cash
  (let [accounts {:ira {:id :ira
                        :account/total-value (d 100000)
                        :account/value (d 20000)
                        :account/allocations {:stocks (d 60)
                                              :bonds (d 40)}}
                  :stocks {:id :stocks
                           :account/value (d 50000)}
                  :bonds {:id :bonds
                          :account/value (d 30000)}}
        adjustments (accounts/allocate (accounts :ira)
                                       accounts
                                       :cash (d 5000))]
    (is (= [[:bonds (d 8000)]
            [:stocks (d 7000)]]
           (->> adjustments
                (sort-by (comp :id :account))
                (map (juxt (comp :id :account) :adj-value))))
        "The extra cash is invested according to the target allocations")
    (is (= (d 15000)
           (->> adjustments
                (map :adj-value)
                (reduce dec/+)))
        "The net change is the cash not held back")))

;; :treasuries has no allocation (a target of zero isn't saved), and :stocks
;; is nearly on target. Its value must be sold, without the shortfall in the
;; other adjustments being taken from :stocks.
(deftest reallocate-a-child-without-an-allocation
  (let [accounts {:ira {:id :ira
                        :account/total-value (d 100000)
                        :account/value (d 0)
                        :account/allocations {:stocks (d 28)
                                              :bonds (d 72)}}
                  :stocks {:id :stocks
                           :account/parent {:id :ira}
                           :account/value (d 27800)}
                  :bonds {:id :bonds
                          :account/parent {:id :ira}
                          :account/value (d 52200)}
                  :treasuries {:id :treasuries
                               :account/parent {:id :ira}
                               :account/value (d 20000)}
                  :other {:id :other
                          :account/value (d 5000)}}
        adjustments (accounts/allocate (accounts :ira) accounts)]
    (is (= [[:bonds (d 72) (d 19800)]
            [:stocks (d 28) (d 200)]
            [:treasuries (d 0) (d -20000)]]
           (->> adjustments
                (sort-by (comp :id :account))
                (map (juxt (comp :id :account)
                           :target-percentage
                           :adj-value))))
        "The child without an allocation has a target of zero and is sold")
    (is (dec/zero? (->> adjustments
                        (map :adj-value)
                        (reduce dec/+ (d 0))))
        "The net change is zero")))

;; :a is overweight by 200 shares at $10, spanning both of its lots
(def ^:private gain-accounts
  {:ira {:id :ira
         :account/total-value (d 10000)
         :account/value (d 0)
         :account/allocations {:a (d 50)
                               :b (d 50)}}
   :a {:id :a
       :account/commodity {:id :aaa}
       :account/quantity (d 700)
       :account/value (d 7000)}
   :b {:id :b
       :account/commodity {:id :bbb}
       :account/quantity (d 300)
       :account/value (d 3000)}})

(def ^:private gain-lots
  [{:lot/commodity {:id :aaa}
    :lot/purchase-date (t/local-date 2020 1 1)
    :lot/purchase-price (d 8)
    :lot/shares-owned (d 100)}
   {:lot/commodity {:id :aaa}
    :lot/purchase-date (t/local-date 2021 1 1)
    :lot/purchase-price (d 11)
    :lot/shares-owned (d 600)}
   {:lot/commodity {:id :aaa}
    :lot/purchase-date (t/local-date 2019 1 1)
    :lot/purchase-price (d 1)
    :lot/shares-owned (d 0)}
   {:lot/commodity {:id :bbb}
    :lot/purchase-date (t/local-date 2020 1 1)
    :lot/purchase-price (d 5)
    :lot/shares-owned (d 300)}])

(defn- est-gains
  [& opts]
  (->> (apply accounts/allocate
              (gain-accounts :ira)
              gain-accounts
              :lots gain-lots
              opts)
       (sort-by (comp :id :account))
       (map (juxt (comp :id :account) :adj-value :est-gain))))

(deftest estimate-the-gain-or-loss-of-each-sale
  (is (= [[:a (d -2000) (d 100)]
          [:b (d 2000) nil]]
         (est-gains))
      "The oldest lots are sold first by default, and purchases have no gain")
  (is (= [[:a (d -2000) (d -200)]
          [:b (d 2000) nil]]
         (est-gains :inventory-method :lifo))
      "The newest lots are sold first with :lifo")
  (is (= [[:a (d -2000) nil]
          [:b (d 2000) nil]]
         (->> (accounts/allocate (gain-accounts :ira) gain-accounts)
              (sort-by (comp :id :account))
              (map (juxt (comp :id :account) :adj-value :est-gain))))
      "No gain is estimated without lots"))

(deftest find-account-by-path
  (let [accounts (map #(hash-map :account/path %)
                      [["Investments"]
                       ["Investments" "IRA"]
                       ["Investments" "Eli's College"]
                       ["Investments" "Fidelity"]
                       ["Investments" "Fidelity"]
                       ["Receivable" "Eli"]])]

    (is (= [["Investments" "Eli's College"]
            ["Investments" "Fidelity"]
            ["Investments" "Fidelity"]
            ["Receivable" "Eli"]]
           (map :account/path (accounts/find-by-path "Eli" accounts))))
    (is (= [["Receivable" "Eli"]]
           (map :account/path (accounts/find-by-path "Rec/Eli" accounts))))
    (is (= [["Receivable" "Eli"]]
           (map :account/path (accounts/find-by-path "Rec:Eli" accounts))))))

(deftest find-account-by-path-excludes-hidden-accounts
  (let [accounts [{:account/path ["Investments" "Fidelity"]}
                  {:account/path ["Investments" "Hidden Fidelity"]
                   :account/hidden true}]]
    (is (= [["Investments" "Fidelity"]]
           (map :account/path (accounts/find-by-path "Fidelity" accounts)))
        "Hidden accounts are excluded from path search results")))

(defn- test-polarization
  [account-type action quantity expected message]
  (let [account {:account/type account-type}]
    (is (= expected
           (accounts/polarize-quantity quantity
                                       action
                                       account))
        message)))

(deftest polarize-a-quantity
  ; Debits
  (test-polarization :asset     :debit (d 100)  (d 100) "A debit in an asset account increases the balance")
  (test-polarization :expense   :debit (d 100)  (d 100) "A debit in an expense account increases the balance")
  (test-polarization :liability :debit (d 100) (d -100) "A debit in an liability account decreases the balance")
  (test-polarization :equity    :debit (d 100) (d -100) "A debit in an equity account decreases the balance")
  (test-polarization :income    :debit (d 100) (d -100) "A debit in an income account decreases the balance")

  ;; Credits
  (test-polarization :asset     :credit (d 100) (d -100) "A credit in an asset account decreases the balance")
  (test-polarization :expense   :credit (d 100) (d -100) "A credit in an expense account dereases the balance")
  (test-polarization :liability :credit (d 100)  (d 100) "A credit in an liability account increases the balance")
  (test-polarization :equity    :credit (d 100)  (d 100) "A credit in an equity account increases the balance")
  (test-polarization :income    :credit (d 100)  (d 100) "A credit in an income account increases the balance"))

(deftest derive-action-from-quantity-and-account
  (is (= :debit  (accounts/derive-action  1 {:account/type :asset})))
  (is (= :credit (accounts/derive-action -1 {:account/type :asset})))
  (is (= :debit  (accounts/derive-action  1 {:account/type :expense})))
  (is (= :credit (accounts/derive-action -1 {:account/type :expense})))
  (is (= :credit (accounts/derive-action  1 {:account/type :income})))
  (is (= :debit  (accounts/derive-action -1 {:account/type :income})))
  (is (= :credit (accounts/derive-action  1 {:account/type :equity})))
  (is (= :debit  (accounts/derive-action -1 {:account/type :equity})))
  (is (= :credit (accounts/derive-action  1 {:account/type :liability})))
  (is (= :debit  (accounts/derive-action -1 {:account/type :liability}))))

(def ^:private standard-accounts
  [{:id :checking
    :account/name "Checking"
    :account/commodity {:id :usd}
    :account/type :asset}
   {:id :savings
    :account/name "Savings"
    :account/commodity {:id :usd}
    :account/type :asset}
   {:id :reserve
    :account/parent {:id :savings}
    :account/name "Reserve"
    :account/commodity {:id :usd}
    :account/type :asset}
   {:id :car
    :account/parent {:id :savings}
    :account/name "Car"
    :account/commodity {:id :usd}
    :account/type :asset}])

(def ^:private standard-supplemental-data
  {:balances {:checking (d 1000)
              :savings (d 0)
              :reserve (d 10000)
              :car (d 5000)}})

(def ^:private commodity-accounts
  [{:id :ira
    :account/name "IRA"
    :account/type :asset
    :account/system-tags #{:trading}
    :account/commodity {:id :usd}}
   {:id :ira-aapl
    :account/parent {:id :ira}
    :account/name "AAPL"
    :account/type :asset
    :account/system-tags #{:tradable}
    :account/commodity {:id :aapl}}
   {:id :ira-msft
    :account/parent {:id :ira}
    :account/name "MSFT"
    :account/type :asset
    :account/system-tags #{:tradable}
    :account/commodity {:id :msft}}
   {:id :four-o-one-k
    :account/name "401k"
    :account/type :asset
    :account/system-tags #{:trading}
    :account/commodity {:id :usd}}
   {:id :four-o-one-k-aapl
    :account/parent {:id :four-o-one-k}
    :account/name "AAPL"
    :account/type :asset
    :account/system-tags #{:tradable}
    :account/commodity {:id :aapl}}
   {:id :four-o-one-k-msft
    :account/parent {:id :four-o-one-k}
    :account/name "MSFT"
    :account/type :asset
    :account/system-tags #{:tradable}
    :account/commodity {:id :msft}}])

(def ^:private commodity-supplemental-data
  {:balances {:ira (d 1000)
              :four-o-one-k (d 2000)}
   :lots {[:ira :aapl] [{:id 300
                         :lot/purchase-date (t/local-date 2020 1 1)}]
          [:ira :msft] [{:id 301
                         :lot/purchase-date (t/local-date 2020 1 1)}]
          [:four-o-one-k :aapl] [{:id 302
                                  :lot/purchase-date (t/local-date 2020 1 1)}
                                 {:id 304
                                  :lot/purchase-date (t/local-date 2020 2 1)}]
          [:four-o-one-k :msft] [{:id 303
                                  :lot/purchase-date (t/local-date 2020 1 1)}]}
   :lot-items {300 [{:transaction/transaction-date (t/local-date 2020 1 1) ; AAPL in IRA
                     :lot-item/action :buy
                     :lot-item/shares (d 100)
                     :lot-item/price (d 10)}]
               301 [{:transaction/transaction-date (t/local-date 2020 1 1) ; MSFT in IRA
                     :lot-item/action :buy
                     :lot-item/shares (d 100)
                     :lot-item/price (d 10)}
                    {:transaction/transaction-date (t/local-date 2020 2 1)
                     :lot-item/action :sell
                     :lot-item/shares (d 50)
                     :lot-item/price (d 9)}]
               302 [{:transaction/transaction-date (t/local-date 2020 1 1); AAPL in 401k
                     :lot-item/action :buy
                     :lot-item/shares (d 100)
                     :lot-item/price (d 10)}]
               303 [{:transaction/transaction-date (t/local-date 2020 1 1) ; MSFT in 401k
                     :lot-item/action :buy
                     :lot-item/shares (d 100)
                     :lot-item/price (d 10)}]
               304 [{:transaction/transaction-date (t/local-date 2020 2 1) ; AAPL in 401k
                     :lot-item/action :buy
                     :lot-item/shares (d 100)
                     :lot-item/price (d 12)}]}
   :prices {:aapl (d 15)
            :msft (d 8)}})

(def ^:private lot-key
  (juxt (comp :id :account/parent)
        (comp :id :account/commodity)))

(defn- valuation-data
  [data]
  (reify accounts/ValuationData
    (fetch-entity [_ _]
      {:entity/settings {:settings/default-commodity {:id :usd}}})
    (fetch-balance
      [_ account]
      (get-in data [:balances (:id account)]))
    (fetch-lots
      [_ account]
      (get-in data [:lots (lot-key account)]))
    (fetch-lot-items
      [_ lot]
      (get-in data [:lot-items (:id lot)]))
    (fetch-price
      [_ commodity]
      (get-in data [:prices (:id commodity)]))))

(deftest valuate-some-accounts
  (testing "Simple accounts (with the default commodity)"
    (let [expected [{:account/name "Checking"
                     :account/value (d 1000)
                     :account/total-value (d 1000)}
                    {:account/name "Savings"
                     :account/value (d 0)
                     :account/children-value (d 15000)
                     :account/total-value (d 15000)}
                    {:account/name "Car"
                     :account/value (d 5000)
                     :account/total-value (d 5000)}
                    {:account/name "Reserve"
                     :account/value (d 10000)
                     :account/total-value (d 10000)}]
          actual (accounts/valuate
              (valuation-data standard-supplemental-data)
              standard-accounts)]
      #?(:clj (is (seq-of-maps-like? expected actual))
         :cljs (is (dgknght.app-lib.test-assertions/seq-of-maps-like? expected actual)))))
  (testing "Simple and commodity accounts"
    (let [expected [{:account/name "401k"
                     :account/value (d 2000)
                     :account/cost-basis (d 5200) ; (d 2000) cash + sum of children
                     :account/total-value (d 5800)
                     :account/gain (d 600)}
                    {:account/name "AAPL"
                     :account/shares-owned (d 200)
                     :account/cost-basis (d 2200)
                     :account/current-price (d 15)
                     :account/total-value (d 3000)
                     :account/gain (d 800)}
                    {:account/name "MSFT"
                     :account/shares-owned (d 100)
                     :account/cost-basis (d 1000)
                     :account/current-price (d 8)
                     :account/total-value (d 800)
                     :account/gain (d -200)}
                    {:account/name "IRA"
                     :account/value (d 1000)
                     :account/cost-basis (d 2500) ; (d 1000) cash + sum of children
                     :account/total-value (d 2900) ; (d 1500) of AAPL + (d 500) of MSFT + (d 1000) in cash
                     :account/gain (d 400)}
                    {:account/name "AAPL"
                     :account/shares-owned (d 100)
                     :account/cost-basis (d 1000)
                     :account/current-price (d 15)
                     :account/total-value (d 1500)
                     :account/gain (d 500)}
                    {:account/name "MSFT"
                     :account/shares-owned (d 50)
                     :account/cost-basis (d 500)
                     :account/current-price (d 8)
                     :account/total-value (d 400)
                     :account/gain (d -100)}]
          actual (accounts/valuate
                   (valuation-data commodity-supplemental-data)
                   commodity-accounts)]
      #?(:clj (is (seq-of-maps-like? expected actual))
         :cljs (is (dgknght.app-lib.test-assertions/seq-of-maps-like? expected actual)))))
  (testing "A commodity account holding shares not acquired through a purchase (no lots)"
    (let [expected [{:account/name "DeFi Wallet"
                     :account/value (d 0)
                     :account/total-value (d 6000)}
                    {:account/name "BTC"
                     :account/value (d 6000)
                     :account/total-value (d 6000)}]
          actual (accounts/valuate
                   (valuation-data {:balances {:wallet (d 0)
                                               :wallet-btc (d 0.08)}
                                    :prices {:btc (d 75000)}})
                   [{:id :wallet
                     :account/name "DeFi Wallet"
                     :account/type :asset
                     :account/system-tags #{:trading}
                     :account/commodity {:id :usd}}
                    {:id :wallet-btc
                     :account/parent {:id :wallet}
                     :account/name "BTC"
                     :account/type :asset
                     :account/system-tags #{:tradable}
                     :account/commodity {:id :btc}}])]
      #?(:clj (is (seq-of-maps-like? expected actual))
         :cljs (is (dgknght.app-lib.test-assertions/seq-of-maps-like? expected actual)))))
  (testing "A subset of accounts whose root's own parent is not included (as when valuating a single budget item and its children)"
    (let [expected [{:account/name "Reserve"
                     :account/value (d 10000)
                     :account/total-value (d 12000)}
                    {:account/name "Reserve Sub"
                     :account/value (d 2000)
                     :account/total-value (d 2000)}]
          actual (accounts/valuate
                   (valuation-data (update-in standard-supplemental-data
                                              [:balances]
                                              assoc :reserve-sub (d 2000)))
                   [{:id :reserve
                     :account/parent {:id :savings} ; :savings is NOT included in this subset
                     :account/name "Reserve"
                     :account/commodity {:id :usd}
                     :account/type :asset}
                    {:id :reserve-sub
                     :account/parent {:id :reserve}
                     :account/name "Reserve Sub"
                     :account/commodity {:id :usd}
                     :account/type :asset}])]
      #?(:clj (is (seq-of-maps-like? expected actual))
         :cljs (is (dgknght.app-lib.test-assertions/seq-of-maps-like? expected actual))))))

(deftest identity-an-action
  (are [v result] (= result (accounts/action? v))
       :debit true
       :credit true
       :add false))

(deftest check-if-an-account-is-a-trading-account
  (is (accounts/trading? {:account/system-tags #{:trading}})
      "An account with the :trading system tag is a trading account")
  (is (accounts/trading? {:account/system-tags #{:trading
                                                 :other}})
      "An account with multiple system tags including :trading is a trading account")
  (is (not (accounts/trading? {:account/system-tags #{:tradable}}))
      "An account with systems tags that do not include :trading is not tradable")
  (is (not (accounts/trading? {:account/system-tags #{}}))
      "An account with no systems tags is not tradable"))

(deftest check-if-an-account-is-a-tradable-account
  (is (accounts/tradable? {:account/system-tags #{:tradable}})
      "An account with the :tradable system tag is a tradable account")
  (is (accounts/tradable? {:account/system-tags #{:tradable
                                                 :other}})
      "An account with multiple system tags including :tradable is a tradable account")
  (is (not (accounts/tradable? {:account/system-tags #{:trading}}))
      "An account with systems tags that do not include :tradable is not tradable")
  (is (not (accounts/tradable? {:account/system-tags #{}}))
      "An account with no systems tags is not tradable"))

(deftest identity-a-parent-only-account
  (is (accounts/parent-only? {:account/system-tags #{:parent-only}})
      "An account with the system tag :parent-only is parent-only")
  (is (not (accounts/parent-only? {:account/system-tags #{:trading}}))
      "An account with systems tags that do not include :parent-only is not parent-only")
  (is (not (accounts/parent-only? {:account/system-tags #{}}))
      "An account with empty systems tags is not parent-only")
  (is (not (accounts/parent-only? {}))
      "An account without systems tags is not parent-only"))

#?(:cljs (deftest save-multiple-accounts
          (let [accounts [{:id 1
                           :account/name "Checking"}
                          {:id 2
                           :account/name "Savings"}]]
            (testing "flawless victory"
              (async
                done
                (a/go
                  (let [result (a/<! (accounts/multi-save
                                       {:process (fn [a ch]
                                                   (a/put! ch (assoc a ::saved true))
                                                   (a/close! ch))}
                                       accounts))]
                    (is (comparable? {:succeeded 2
                                      :errors []
                                      :results [{:id 1
                                                 :account/name "Checking"
                                                 ::saved true}
                                                {:id 2
                                                 :account/name "Savings"
                                                 ::saved true}]}
                                     result)
                        "The results are returned with success count and no errors.")
                    (done)))))
            (testing "an error"
              (a/go
                (let [result (a/<! (accounts/multi-save
                                     {:process (fn [act ch]
                                                 (if (= 1 (:id act))
                                                   (a/put! ch (assoc act ::saved true))
                                                   (a/put! ch (ex-info "Unable to save" {:account act}))))}
                                     accounts))]
                  (is (comparable? {:succeeded 1
                                    :errors ["Unable to save"]
                                    :results [{:id 1
                                               :account/name "Checking"
                                               ::saved true}]}
                                   result)
                      "The results are returned with success count and any thrown errors.")))))))

(deftest identify-a-transfer-destination
  (is (accounts/transfer-destination? #:account{:type :asset
                                                :system-tags #{:trading}})
      "A trading account can receive a transfer")
  (is (accounts/transfer-destination? #:account{:type :asset})
      "An asset account that isn't a trading account yet can receive a transfer")
  (is (not (accounts/transfer-destination? #:account{:type :asset
                                                     :system-tags #{:tradable}}))
      "A commodity account can't receive a transfer")
  (is (not (accounts/transfer-destination? #:account{:type :income}))
      "A non-asset account can't receive a transfer"))

(deftest find-the-unused-accounts
  (is (= #{3 4}
         (accounts/unused-ids
           [{:id 1}
            {:id 2
             :account/parent-ids [1]
             :account/transaction-date-range [(t/local-date 2020 1 1)
                                              (t/local-date 2020 1 1)]}
            {:id 3
             :account/parent-ids [1]}
            {:id 4}]))
      "An account is unused when neither it nor any descendant has a transaction"))

(deftest identify-a-threshold-breach
  (let [account #:account{:minimum-balance (d 100)
                          :maximum-balance (d 1000)}]
    (are [balance expected] (= expected
                               (accounts/threshold-breach account balance))
         (d 99)   :below-minimum
         (d 100)  nil
         (d 1000) nil
         (d 1001) :above-maximum
         nil      nil))
  (is (= :below-minimum
         (accounts/threshold-breach #:account{:minimum-balance (d 0)}
                                    (d -1)))
      "A minimum can be given without a maximum")
  (is (nil? (accounts/threshold-breach {} (d -1000)))
      "An account without thresholds is never breached"))

(deftest identify-a-threshold-breached-by-a-change
  (let [checking #:account{:type :asset}
        savings #:account{:type :asset
                          :minimum-balance (d 500)
                          :maximum-balance (d 10000)}
        card #:account{:type :liability}]
    (is (= :overdrawn (accounts/change-breach checking (d -1) (d -10)))
        "An asset account without a minimum is overdrawn below zero")
    (is (nil? (accounts/change-breach checking (d 0) (d -10)))
        "An asset account at zero isn't overdrawn")
    (is (= :below-minimum (accounts/change-breach savings (d 499) (d -10)))
        "A decrease can take the balance below the minimum")
    (is (nil? (accounts/change-breach savings (d 499) (d 10)))
        "An increase doesn't break the minimum, even when still below it")
    (is (= :above-maximum (accounts/change-breach savings (d 10001) (d 10)))
        "An increase can take the balance above the maximum")
    (is (nil? (accounts/change-breach savings (d 10001) (d -10)))
        "A decrease doesn't break the maximum, even when still above it")
    (is (nil? (accounts/change-breach card (d -100) (d -10)))
        "A liability account without thresholds has no floor")
    (is (= :below-minimum
           (accounts/change-breach #:account{:type :asset
                                             :minimum-balance (d -500)}
                                   (d -501)
                                   (d -10)))
        "A minimum below zero replaces the overdraw floor")
    (is (nil? (accounts/change-breach #:account{:type :asset
                                                :minimum-balance (d -500)}
                                      (d -100)
                                      (d -10)))
        "A balance above a negative minimum isn't warned about")))

(deftest nest-accounts-with-and-without-a-cost-basis
  (let [parent (->> [{:id 1
                      :account/name "Investments"
                      :account/type :asset
                      :account/value (d 50)}
                     {:id 2
                      :account/name "Savings"
                      :account/type :asset
                      :account/parent {:id 1}
                      :account/value (d 100)}
                     {:id 3
                      :account/name "Fund"
                      :account/type :asset
                      :account/parent {:id 1}
                      :account/value (d 12)
                      :account/cost-basis (d 10)}]
                    accounts/nest
                    (mapcat :accounts)
                    first)]
    (is (= (d 160) (:account/cost-basis parent))
        "The value of a child without a cost basis is included in the cost basis")
    (is (= (d 2) (:account/gain parent))
        "Only a child with a cost basis contributes to the gain")))
