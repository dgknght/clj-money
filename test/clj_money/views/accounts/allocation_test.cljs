(ns clj-money.views.accounts.allocation-test
  (:require [cljs.test :refer [deftest is]]
            [reagent.core :as r]
            [clj-money.state :refer [app-state]]
            [clj-money.api.lots :as lots]
            [clj-money.views.accounts.allocation :as alloc]))

(def ^:private ira
  {:id "ira"
   :account/name "IRA"
   :account/system-tags #{:trading}
   :account/value 100M
   :account/total-value 1100M
   :account/allocations {"vti" 60M
                         "cash" 40M}})

(def ^:private vti
  {:id "vti"
   :account/name "Vanguard Total Stock Market ETF"
   :account/parent {:id "ira"}
   :account/commodity {:id "vti-commodity"}
   :account/system-tags #{:tradable}
   :account/quantity 10M
   :account/value 1000M
   :account/total-value 1000M})

(def ^:private cash
  {:id "cash"
   :account/name "Money Market"
   :account/parent {:id "ira"}
   :account/commodity {:id "usd"}
   :account/quantity 0M
   :account/value 0M
   :account/total-value 0M})

(def ^:private commodities
  {"vti-commodity" {:id "vti-commodity"
                    :commodity/symbol "VTI"
                    :commodity/name "Vanguard Total Stock Market ETF"}
   "usd" {:id "usd"
          :commodity/symbol "USD"
          :commodity/name "US Dollar"}})

(defn- account-cells
  "Renders the allocation form for the IRA and returns the contents of the
  Account column, in the order of the account names"
  []
  (let [accounts (:accounts @app-state)]
    (swap! app-state assoc :accounts [ira vti cash])
    (try
      (let [render (with-redefs [lots/select (fn [& _])]
                     (alloc/asset-allocation (r/atom {:account ira
                                                      :cash 100M
                                                      :withdrawal 0M})))
            rows (->> (render nil :commodities commodities)
                      (tree-seq coll? seq)
                      (filter #(and (vector? %)
                                    (= :tr (first %))
                                    (:key (meta %)))))]
        (mapv #(second (nth % 2)) rows))
      (finally
        (swap! app-state assoc :accounts accounts)))))

(deftest show-the-commodity-symbol-of-a-tradable-account
  (let [[cash-cell vti-cell] (account-cells)]
    (is (= [:span {:title "Vanguard Total Stock Market ETF"} "VTI"]
           vti-cell)
        "A tradable account shows its symbol, with its name in the tool tip")
    (is (= "Money Market" cash-cell)
        "An account that isn't tradable shows its name")))
