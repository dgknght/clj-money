(ns clj-money.lots-test
  (:require [clojure.test :refer [is testing]]
            [java-time.api :as t]
            [dgknght.app-lib.test_assertions]
            [clj-money.entities :as entities]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.factories.user-factory]
            [clj-money.trading :as trading]
            [clj-money.lots :as lots]
            [clj-money.test-context :refer [with-context
                                            basic-context
                                            find-account
                                            find-commodity
                                            find-transaction]]
            [clj-money.test-helpers :refer [dbtest
                                            propagated]]))

(def ^:private lots-context
  (conj basic-context
        #:commodity{:name "Apple"
                    :entity "Personal"
                    :symbol "AAPL"
                    :exchange :nasdaq
                    :type :stock}
        #:account{:name "IRA"
                  :entity "Personal"
                  :type :asset
                  :commodity "USD"
                  :system-tags #{:trading}}
        #:account{:name "401k"
                  :entity "Personal"
                  :type :asset
                  :commodity "USD"
                  :system-tags #{:trading}}
        #:trade{:type :purchase
                :entity "Personal"
                :account "IRA"
                :commodity "AAPL"
                :shares 100M
                :value 1000M
                :date (t/local-date 2016 1 2)}
        #:trade{:type :purchase
                :entity "Personal"
                :account "IRA"
                :commodity "AAPL"
                :shares 50M
                :value 600M
                :date (t/local-date 2016 2 2)}
        #:trade{:type :sale
                :entity "Personal"
                :account "IRA"
                :commodity "AAPL"
                :inventory-method :fifo
                :shares 100M
                :value 1500M
                :date (t/local-date 2016 3 2)}
        #:trade{:type :sale
                :entity "Personal"
                :account "IRA"
                :commodity "AAPL"
                :inventory-method :fifo
                :shares 20M
                :value 300M
                :date (t/local-date 2016 4 2)}))

(def ^:private emptied-lot
  #:lot{:purchase-date (t/local-date 2016 1 2)
        :purchase-price 10M
        :shares-purchased 100M
        :shares-owned 0M})

(def ^:private open-lot
  #:lot{:purchase-date (t/local-date 2016 2 2)
        :purchase-price 12M
        :shares-purchased 50M
        :shares-owned 30M})

(defn- select-lots
  [account & {:as opts}]
  (lots/select {:lot/account (find-account account)}
               (assoc opts :sort [:lot/purchase-date])))

(dbtest select-lots-with-derived-values
  (with-context lots-context
    (is (seq-of-maps-like? [emptied-lot open-lot]
                           (select-lots "IRA")))
    (testing "only open lots"
      (is (seq-of-maps-like? [open-lot]
                             (select-lots "IRA" :open? true))))
    (testing "no matching lots"
      (is (empty? (select-lots "401k"))))))

(dbtest derive-values-after-a-partial-transfer
  (with-context lots-context
    (propagated (trading/transfer
                  #:transfer{:commodity (find-commodity "AAPL")
                             :from-account (find-account "IRA")
                             :to-account (find-account "401k")
                             :shares 10M
                             :date (t/local-date 2016 5 2)}))
    (is (seq-of-maps-like? [(assoc open-lot :lot/shares-owned 20M)]
                           (select-lots "IRA" :open? true)))
    (is (seq-of-maps-like? [(assoc open-lot
                                   :lot/shares-purchased 10M
                                   :lot/shares-owned 10M)]
                           (select-lots "401k")))
    (is (comparable? {:commodity/shares-owned 30M}
                     (entities/find (find-commodity "AAPL")))
        "The total for the commodity is unchanged")))

(dbtest derive-values-after-undoing-a-sale
  (with-context lots-context
    (propagated (trading/unsell
                  (find-transaction [(t/local-date 2016 4 2)
                                     #"^Sell 20\.000 shares of AAPL"])))
    (is (seq-of-maps-like? [emptied-lot
                            (assoc open-lot :lot/shares-owned 50M)]
                           (select-lots "IRA")))
    (is (comparable? {:commodity/shares-owned 50M}
                     (entities/find (find-commodity "AAPL")))
        "The total for the commodity includes the restored shares")))

(dbtest a-sale-updates-the-commodity-total
  (with-context lots-context
    (propagated (trading/sell #:trade{:account (find-account "IRA")
                                      :commodity (find-commodity "AAPL")
                                      :shares 5M
                                      :value 75M
                                      :date (t/local-date 2016 5 2)}))
    (is (comparable? {:commodity/shares-owned 25M}
                     (entities/find (find-commodity "AAPL"))))))

(dbtest a-split-leaves-no-residual-shares
  ; At 3 for 2, each item is rounded to a whole number of shares:
  ; 7 -> 11, 1 -> 2, 1 -> 2, 1 -> 2, which leaves 5, but 4 -> 6
  (with-context lots-context
    (let [account (find-account "401k")
          aapl (find-commodity "AAPL")
          trade (fn [f month shares]
                  (propagated
                    (f #:trade{:account account
                               :commodity aapl
                               :shares shares
                               :value (* 10M shares)
                               :date (t/local-date 2016 month 5)})))]
      (trade trading/buy 5 7M)
      (doseq [month [6 7 8]]
        (trade trading/sell month 1M))
      (propagated (trading/split #:split{:date (t/local-date 2016 9 5)
                                         :commodity aapl
                                         :account account
                                         :shares-gained 2M}))
      (is (seq-of-maps-like? [#:lot{:shares-owned 6M}]
                             (select-lots "401k")))
      (is (comparable? {:commodity/shares-owned 36M}
                       (entities/find aapl))
          "The total for the commodity includes the shares gained"))))
