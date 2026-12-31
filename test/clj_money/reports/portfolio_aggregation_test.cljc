(ns clj-money.reports.portfolio-aggregation-test
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [cljs.test :refer [deftest is testing]])
            #?(:clj [java-time.api :as t]
               :cljs [cljs-time.core :as t])
            [clj-money.decimal :refer [d]]
            [clj-money.reports.portfolio-aggregation :refer [aggregate]]))

(def ^:private usd
  {:id 1
   :commodity/name "Cash"
   :commodity/symbol "USD"
   :commodity/default? true})

(def ^:private aapl
  {:id 2
   :commodity/name "Apple, Inc."
   :commodity/symbol "AAPL"})

(defn- trading-account
  [id name value cost-basis gain]
  {:id id
   :account/name name
   :account/type :asset
   :account/system-tags #{:trading}
   :account/commodity usd
   :account/value (d value)
   :account/cost-basis (d cost-basis)
   :account/gain (d gain)})

(def ^:private accounts
  [(trading-account 10 "IRA" 500 1200 100)
   {:id 11
    :account/name "AAPL"
    :account/type :asset
    :account/system-tags #{:tradable}
    :account/parent {:id 10}
    :account/commodity aapl
    :account/shares-purchased (d 70)
    :account/shares-owned (d 70)
    :account/value (d 800)
    :account/cost-basis (d 700)
    :account/gain (d 100)
    :account/lots [{:id 100
                    :lot/purchase-date (t/local-date 2015 2 1)
                    :lot/shares-purchased (d 70)
                    :lot/shares-owned (d 70)
                    :lot/value (d 800)
                    :lot/cost-basis (d 700)
                    :lot/gain (d 100)}]}
   (trading-account 20 "401k" 300 600 0)
   ; shares that arrived without a purchase have no lots or cost basis
   {:id 21
    :account/name "AAPL"
    :account/type :asset
    :account/system-tags #{:tradable}
    :account/parent {:id 20}
    :account/commodity aapl
    :account/shares-owned (d 30)
    :account/value (d 300)}])

(def ^:private summarize
  (juxt :report/caption
        :report/style
        :report/parent-ids
        :report/current-value
        :report/gain-loss))

(deftest aggregate-by-account
  (is (= [["401k" :header [] (d 600) (d 0)]
          ["Cash" :subheader [20] (d 300) (d 0)]
          ["AAPL" :subheader [20] (d 300) (d 0)]
          ["IRA" :header [] (d 1300) (d 100)]
          ["Cash" :subheader [10] (d 500) (d 0)]
          ["AAPL" :subheader [10] (d 800) (d 100)]
          ["2/1/2015" :data [10 11] (d 800) (d 100)]
          ["Total" :summary nil (d 1900) (d 100)]]
         (map summarize (aggregate :by-account accounts)))
      "Commodities and their lots are nested under the account that holds them"))

(deftest aggregate-by-commodity
  (let [rows (aggregate :by-commodity accounts)]
    (is (= [["USD" :header [] (d 800) (d 0)]
            ["IRA" :data [1] (d 500) nil]
            ["401k" :data [1] (d 300) nil]
            ["AAPL" :header [] (d 1100) (d 100)]
            ["2/1/2015" :data [2] (d 800) (d 100)]
            ["Total" :summary nil (d 1900) (d 100)]]
           (map summarize rows))
        "The holdings of all of the accounts are combined, with cash first")
    (is (= (d 100)
           (:report/shares-owned (nth rows 3)))
        "Shares are totaled across accounts")))

(deftest calculate-the-gain-loss-percent
  (testing "with a cost basis"
    (is (= (d "0.143")
           (->> (aggregate :by-account accounts)
                (filter #(= 11 (:id %)))
                first
                :report/gain-loss-percent))
        "The percent is rounded to 3 significant digits"))
  (testing "without a cost basis"
    (let [free (-> (nth accounts 1)
                   (assoc :account/cost-basis (d 0)
                          :account/gain (d 800))
                   (update-in [:account/lots 0] assoc
                              :lot/cost-basis (d 0)
                              :lot/gain (d 800)))]
      (doseq [method [:by-account :by-commodity]]
        (is (every? #(= (d 0) (:report/gain-loss-percent %))
                    (aggregate method [free]))
            "The percent is zero")))))

(def ^:private total
  (comp (juxt :report/cost-basis
              :report/current-value
              :report/gain-loss)
        last))

(deftest totals-do-not-depend-on-the-method
  (let [[ira ira-aapl four-o-one-k four-o-one-k-aapl] accounts
        ; the server doesn't set these for an account with no children that
        ; have a cost basis
        four-o-one-k (dissoc four-o-one-k :account/cost-basis :account/gain)]
    (testing "when an account holds shares with and without lots"
      (let [accounts [ira
                      ira-aapl
                      (assoc four-o-one-k-aapl
                             :account/name "MSFT"
                             :account/parent {:id 10}
                             :account/commodity {:id 3
                                                 :commodity/name "Microsoft, Inc."
                                                 :commodity/symbol "MSFT"})]]
        (doseq [method [:by-account :by-commodity]]
          (is (= [(d 1500) (d 1600) (d 100)]
                 (total (aggregate method accounts)))
              "Shares without lots are counted at their current value"))))
    (testing "when an account holds only shares without lots"
      (doseq [method [:by-account :by-commodity]]
        (is (= [(d 600) (d 600) (d 0)]
               (total (aggregate method [four-o-one-k four-o-one-k-aapl])))
            "Shares without lots are counted at their current value")))))

(deftest aggregate-no-accounts
  (doseq [method [:by-account :by-commodity]]
    (is (= [["Total" :summary nil (d 0) (d 0)]]
           (map summarize (aggregate method []))))))
