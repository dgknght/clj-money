(ns clj-money.entities.lots-test
  (:require [clojure.test :refer [is]]
            [java-time.api :as t]
            [clj-factory.core :refer [factory]]
            [dgknght.app-lib.test_assertions]
            [clj-money.util :as util]
            [clj-money.entities :as entities]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.factories.user-factory]
            [clj-money.test-context :refer [with-context
                                            find-account
                                            find-commodity
                                            find-lot]]
            [clj-money.entity-helpers :refer [assert-invalid
                                             assert-created]]
            [clj-money.test-helpers :refer [dbtest
                                            put-and-propagate]]))

(def ^:private lot-context
  [(factory :user {:user/email "john@doe.com"})
   #:entity{:name "Personal"
            :user "john@doe.com"}
   #:commodity{:name "US Dollar"
               :entity "Personal"
               :symbol "USD"
               :type :currency}
   #:commodity{:name "Apple"
               :entity "Personal"
               :symbol "AAPL"
               :exchange :nasdaq
               :type :stock}
   #:account{:name "IRA"
             :entity "Personal"
             :type :asset
             :commodity "USD"}
   #:account{:name "Dining"
             :entity "Personal"
             :type :expense
             :commodity "USD"}
   #:account{:name "Checking"
             :entity "Personal"
             :type :asset
             :commodity "USD"}])

(defn- attributes []
  #:lot{:commodity (find-commodity "AAPL")
        :account (find-account "IRA")
        :purchase-date (t/local-date 2017 3 2)})

(dbtest create-a-lot
  (with-context lot-context
    (assert-created (attributes) :refs [:lot/commodity :lot/account])))

(dbtest commodity-is-required
  (with-context lot-context
    (assert-invalid (dissoc (attributes) :lot/commodity)
                    {:lot/commodity ["Commodity is required"]})))

(dbtest account-is-required
  (with-context lot-context
    (assert-invalid (dissoc (attributes) :lot/account)
                    {:lot/account ["Account is required"]})))

(dbtest account-id-must-reference-an-asset-account
  (with-context lot-context
    (assert-invalid (assoc (attributes) :lot/account (find-account "Dining"))
                    {:lot/account ["Account must be an asset"]})))

(dbtest purchase-date-is-required
  (with-context lot-context
    (assert-invalid (dissoc (attributes) :lot/purchase-date)
                    {:lot/purchase-date ["Purchase date is required"]})))

(dbtest purchase-date-must-be-a-date
  (with-context lot-context
    (assert-invalid (assoc (attributes) :lot/purchase-date "not-a-date")
                    {:lot/purchase-date ["Purchase date is invalid"]})))

(def ^:private existing-lot-context
  (conj lot-context
        #:trade{:type :purchase
                :entity "Personal"
                :account "IRA"
                :commodity "AAPL"
                :shares 100M
                :value 1000M
                :date (t/local-date 2016 3 2)}))

(dbtest update-a-lot
  (with-context existing-lot-context
    (let [lot (find-lot ["IRA" "AAPL"])
          purchase-date (t/local-date 2016 3 3)]
      (is (comparable? #:lot{:purchase-date purchase-date}
                       (-> lot
                           (assoc :lot/purchase-date purchase-date)
                           entities/put))
          "The return value has the specified attributes")
      (is (comparable? #:lot{:purchase-date purchase-date}
                       (entities/find lot))
          "The retrieved value has the specified attributes"))))

(dbtest derived-values-are-not-saved
  (with-context existing-lot-context
    (let [lot (find-lot ["IRA" "AAPL"])
          derived [:lot/purchase-price
                   :lot/shares-purchased
                   :lot/shares-owned]]
      (is (every? lot derived)
          "The lot in the context has the derived values")
      (is (not-any? (entities/put lot) derived)
          "The return value doesn't have the derived values")
      (is (not-any? (entities/find lot) derived)
          "The retrieved value doesn't have the derived values"))))

(def ^:private two-commodity-context
  (conj existing-lot-context
        #:commodity{:name "Microsoft"
                    :entity "Personal"
                    :symbol "MSFT"
                    :exchange :nasdaq
                    :type :stock}))

(dbtest change-a-lot-commodity
  (with-context two-commodity-context
    (put-and-propagate (assoc (find-lot ["IRA" "AAPL"])
                              :lot/commodity
                              (util/->entity-ref (find-commodity "MSFT"))))
    (is (comparable? #:commodity{:shares-owned 0M}
                     (entities/find (find-commodity "AAPL")))
        "The shares owned for the old commodity are reduced")
    (is (comparable? #:commodity{:shares-owned 100M}
                     (entities/find (find-commodity "MSFT")))
        "The shares owned for the new commodity are increased")))

(dbtest search-lots-by-account
  (with-context existing-lot-context
    (let [ira (find-account "IRA")]
      (is (seq-of-maps-like? [#:lot{:commodity (util/->entity-ref (find-commodity "AAPL"))
                                    :account (util/->entity-ref ira)
                                    :purchase-date (t/local-date 2016 3 2)}]
                             (entities/select {:lot/account (find-account "IRA")}))))))

; Test unrealized-gains with:
;   Date that precedes some purchases
;   Date that precedes some sales
