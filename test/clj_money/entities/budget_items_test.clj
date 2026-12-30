(ns clj-money.entities.budget-items-test
  (:require [clojure.pprint :refer [pprint]]
            [clojure.test :refer [is]]
            [java-time.api :as t]
            [dgknght.app-lib.test-assertions]
            [clj-money.util :as util]
            [clj-money.db.ref]
            [clj-money.entities.ref]
            [clj-money.entities :as entities]
            [clj-money.entity-helpers :as helpers :refer [assert-invalid
                                                         assert-updated]]
            [clj-money.test-context :refer [with-context
                                            basic-context
                                            find-account
                                            find-budget]]
            [clj-money.test-helpers :refer [dbtest]]))

(defn- attributes []
  #:budget-item{:account (util/->entity-ref (find-account "Groceries")) 
                :periods [101M 102M 103M]})

(def ^:private ctx
  (conj basic-context
        #:budget{:name "2016"
                 :entity "Personal"
                 :period [3 :month]
                 :start-date (t/local-date 2016 1 1)}))

(dbtest create-a-budget-item
  (with-context ctx
    (let [budget (find-budget "2016")]
      (assert-updated budget
                      {:budget/items [(attributes)]}))))

(dbtest account-is-required
  (with-context ctx
    (assert-invalid
      (assoc (find-budget "2016")
             :budget/items
             (dissoc (attributes) :budget-item/account))
      {:budget/items {0 ["Value is invalid"]}})))

(dbtest account-must-belong-to-budget-entity
  (with-context ctx
    (assert-invalid
      (assoc (find-budget "2016")
             :budget/items
             [(assoc (attributes)
                    :budget-item/account (find-account "Sales"))])
      {:budget/items
       ["Account must belong to the same entity as the budget"]})))

(dbtest period-count-must-match-the-budget
  (with-context ctx
    (assert-invalid
      (assoc (find-budget "2016")
             :budget/items
             [(assoc (attributes)
                    :budget-item/periods [101M])])
      {:budget-item/periods ["Must have the number of periods specified by the budget"]})))

(dbtest a-total-based-spec-can-be-specified
  (with-context ctx
    (assert-updated
      (find-budget "2016")
      {:budget/items [(assoc (attributes)
                             :budget-item/spec {:total 1200M})]})))

(dbtest an-average-based-spec-can-be-specified
  (with-context ctx
    (assert-updated
      (find-budget "2016")
      {:budget/items [(assoc (attributes)
                             :budget-item/spec {:average 120M})]})))

(dbtest a-week-based-spec-can-be-specified
  (with-context ctx
    (assert-updated
      (find-budget "2016")
      {:budget/items [(assoc (attributes)
                             :budget-item/spec {:start-date (t/local-date 2016 1 2)
                                                :amount 100M
                                                :week-count 2})]})))

(dbtest a-historical-spec-can-be-specified
  (with-context ctx
    (assert-updated
      (find-budget "2016")
      {:budget/items [(assoc (attributes)
                             :budget-item/spec {:start-date (t/local-date 2016 1 1)
                                                :round-to 2})]})))

(def ^:private existing-context
  (conj basic-context
        #:budget{:name "2016"
                 :entity "Personal"
                 :period [3 :month]
                 :start-date (t/local-date 2016 1 1)
                 :items [#:budget-item{:account "Groceries"
                                       :periods [101M 102M 103M]
                                       :spec {:total 1000M}}]}))

(dbtest update-a-budget-item
  (with-context existing-context
    (let [{:as budget :budget/keys [items]} (find-budget "2016")]
      (assert-updated budget
                      {:budget/items (assoc-in items
                                               [0 :budget-item/periods]
                                               [111M 222M 333M])}))))

(dbtest update-a-budget-item-spec
  (with-context existing-context
    (let [{:as budget :budget/keys [items]} (find-budget "2016")]
      (assert-updated budget
                      {:budget/items (assoc-in items
                                               [0 :budget-item/spec]
                                               {:average 100M})}))))

(def ^:private weekly-spec
  {:start-date (t/local-date 2016 1 2)
   :amount 100M
   :week-count 2})

(defn- find-item []
  (-> (find-budget "2016") entities/find :budget/items first))

(defn- put-spec-by-budget
  [spec & {:keys [budget]}]
  (entities/put (assoc-in (or budget
                              (entities/find (find-budget "2016")))
                          [:budget/items 0 :budget-item/spec]
                          spec)))

(defn- put-spec-by-item
  [spec]
  (entities/put (assoc (entities/find-by {:id (:id (find-item))}
                                         :entity-type :budget-item)
                       :budget-item/spec spec)))

(dbtest replace-a-spec-with-another-type-by-saving-the-budget
  (with-context existing-context
    (put-spec-by-budget weekly-spec)
    (is (= weekly-spec (:budget-item/spec (find-item))))
    (put-spec-by-budget {:average 100M})
    (is (= {:average 100M} (:budget-item/spec (find-item))))))

(dbtest replace-a-spec-with-another-type-by-saving-the-item
  (with-context existing-context
    (put-spec-by-item weekly-spec)
    (is (= weekly-spec (:budget-item/spec (find-item))))
    (put-spec-by-item {:average 100M})
    (is (= {:average 100M} (:budget-item/spec (find-item))))))

(dbtest remove-a-spec-by-saving-the-budget
  (with-context existing-context
    (put-spec-by-budget nil)
    (is (nil? (:budget-item/spec (find-item))))))

(dbtest remove-a-spec-by-saving-a-selected-budget
  (with-context existing-context
    (put-spec-by-budget nil
                        :budget (entities/find-by {:budget/name "2016"}
                                                  :include #{:budget/items}))
    (is (nil? (:budget-item/spec (find-item))))))

(dbtest keep-an-unchanged-spec-when-saving-the-budget
  (with-context existing-context
    (entities/put (assoc (entities/find (find-budget "2016"))
                         :budget/name "renamed"))
    (is (= {:total 1000M}
           (->> {:budget/name "renamed"}
                entities/find-by
                entities/find
                :budget/items
                first
                :budget-item/spec)))))

(dbtest remove-a-spec-by-saving-the-item
  (with-context existing-context
    (put-spec-by-item nil)
    (is (nil? (:budget-item/spec (find-item))))))

(dbtest remove-an-item
  (with-context existing-context
    (let [budget (find-budget "2016")
          [result
           [before after]] (helpers/capture-change
                             :budget
                             #(entities/put (assoc budget :budget/items [])
                                            :publisher %))]
      (is (nil? (seq (:budget/items result)))
          "The item is removed from the return value")
      (is (nil? (seq (:budget/items (entities/find budget))))
          "The item is removed from the retrieved value")
      (is (= budget before)
          "The before value is published")
      (is (= result after)
          "The after value is published"))))
