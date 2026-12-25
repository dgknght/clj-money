(ns clj-money.entities.entities-test
  (:require [clojure.test :refer [is testing]]
            [clojure.pprint :refer [pprint]]
            [clojure.java.io :as io]
            [java-time.api :as t]
            [dgknght.app-lib.test-assertions]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.test-context :refer [with-context
                                            basic-context
                                            find-user
                                            find-account
                                            find-commodity
                                            find-entity
                                            find-image
                                            find-price
                                            find-attachment
                                            find-budget-item
                                            find-scheduled-transaction
                                            find-grant
                                            find-lot
                                            find-lot-note
                                            find-reconciliation]]
            [clj-factory.core :refer [factory]]
            [clj-money.entity-helpers :as helpers :refer [assert-invalid
                                                         assert-updated
                                                         assert-deleted]]
            [clj-money.images.sql]
            [clj-money.util :as util]
            [clj-money.entities :as entities]
            [clj-money.factories.user-factory]
            [clj-money.test-helpers :refer [dbtest]]))

(def ^:private entity-context
  [(factory :user {:user/email "john@doe.com"})
   (factory :user {:user/email "jane@doe.com"})])

(def ^:private list-context
  (conj entity-context
        #:entity{:name "Personal"
                 :user "john@doe.com"}
        #:entity{:name "Business"
                 :user "john@doe.com"}
        #:commodity{:entity "Personal"
                    :type :currency
                    :name "US Dollar"
                    :symbol "USD"}
        #:account{:entity "Personal"
                  :type :expense
                  :name "Dining"}
        #:account{:entity "Personal"
                  :type :expense
                  :name "Groceries"}))

(defn- attributes []
  #:entity{:name "Personal"
           :user (find-user "john@doe.com")})

(defn- assert-created
  [attr]
  (helpers/assert-created attr :refs [:entity/user]))

(dbtest create-an-entity
  (with-context entity-context
    (testing "An entity can be created with minimal attributes"
      (assert-created (attributes)))
    (testing "An entity can be created with all attributes"
      (assert-created
        #:entity{:name "Business"
                 :user (find-user "john@doe.com")
                 :settings #:settings{:inventory-method :fifo
                                      :expense-hints ["Hint 1"
                                                      "Hint 2"]}}))))

(dbtest name-is-required
  (with-context entity-context
    (assert-invalid (dissoc (attributes) :entity/name)
                    {:entity/name ["Name is required"]})))

(dbtest name-is-unique-for-a-user
  (with-context list-context
    (assert-invalid (attributes)
                    {:entity/name ["Name is already in use"]})))

(dbtest name-can-be-duplicated-between-users
  (with-context list-context
    (let [user (find-user "jane@doe.com") ]
      (assert-created (assoc (attributes)
                             :entity/user user)))))

(dbtest get-a-list-of-entities
  (with-context list-context
    (let [user (find-user "john@doe.com")]
      (is (seq-of-maps-like? [{:entity/name "Business"}
                              {:entity/name "Personal"}]
                             (entities/select {:entity/user user}
                                              :sort [[:entity/name :asc]]))
          "Entities matching the criteria are returned"))))

(dbtest update-an-entity
  (with-context list-context
    (let [dining (find-account "Dining")
          groceries (find-account "Groceries")]
      (assert-updated (find-entity "Personal")
                      #:entity{:name "Entity Y"
                               :transaction-date-range [(t/local-date 2020 1 1)
                                                        (t/local-date 2020 12 31)]
                               :price-date-range [(t/local-date 2020 1 1)
                                                  (t/local-date 2020 12 31)]
                               :settings {:settings/monitored-accounts (->> [dining
                                                                             groceries]
                                                                            (map util/->entity-ref)
                                                                            set)}}))))

(dbtest remove-a-monitored-account
  (with-context list-context
    (let [dining (find-account "Dining")
          groceries (find-account "Groceries")
          entity (entities/put
                   (assoc (find-entity "Personal")
                          :entity/settings
                          {:settings/monitored-accounts
                           (->> [dining groceries]
                                (map util/->entity-ref)
                                set)}))
          updated (entities/put
                    (assoc-in entity
                              [:entity/settings :settings/monitored-accounts]
                              #{(util/->entity-ref dining)}))]
      (is (= #{(:id dining)}
             (->> updated :entity/settings :settings/monitored-accounts (map :id) set))
          "The result no longer includes the removed account")
      (is (= #{(:id dining)}
             (->> (entities/find-by {:entity/name "Personal"})
                  :entity/settings
                  :settings/monitored-accounts
                  (map :id)
                  set))
          "The removal persists when the entity is re-fetched"))))

(dbtest persist-monitor-order
  (with-context list-context
    (let [dining (find-account "Dining")
          groceries (find-account "Groceries")
          entity (entities/put
                   (assoc (find-entity "Personal")
                          :entity/settings
                          {:settings/monitored-accounts
                           (->> [dining groceries]
                                (map util/->entity-ref)
                                set)
                           :settings/monitor-order
                           [(:id groceries) (:id dining)]}))]
      (is (= [(:id groceries) (:id dining)]
             (get-in entity [:entity/settings :settings/monitor-order]))
          "The order is returned after the initial save")
      (is (= [(:id groceries) (:id dining)]
             (->> (entities/find-by {:entity/name "Personal"})
                  :entity/settings
                  :settings/monitor-order))
          "The order persists when the entity is re-fetched"))))

(defn- ingestion-settings
  [entity]
  (-> entity
      :entity/settings
      (select-keys [:settings/payment-methods
                    :settings/expense-accounts
                    :settings/expense-hints])
      (update-vals #(if (set? %) (set (map :id %)) %))))

(dbtest update-receipt-ingestion-settings
  (with-context list-context
    (let [dining (find-account "Dining")
          groceries (find-account "Groceries")
          entity (entities/put
                   (assoc (find-entity "Personal")
                          :entity/settings
                          #:settings{:payment-methods #{(util/->entity-ref dining)
                                                        (util/->entity-ref groceries)}
                                     :expense-accounts #{(util/->entity-ref dining)
                                                         (util/->entity-ref groceries)}
                                     :expense-hints ["Hint 1" "Hint 2"]}))
          expected #:settings{:payment-methods #{(:id dining) (:id groceries)}
                              :expense-accounts #{(:id dining) (:id groceries)}
                              :expense-hints ["Hint 1" "Hint 2"]}]
      (is (= expected (ingestion-settings entity))
          "The settings are returned after the initial save")
      (is (= expected (ingestion-settings (entities/find-by {:entity/name "Personal"})))
          "The settings persist when the entity is re-fetched")
      (testing "accounts and hints can be removed"
        (let [updated (entities/put
                        (update-in entity
                                   [:entity/settings]
                                   assoc
                                   :settings/payment-methods #{(util/->entity-ref dining)}
                                   :settings/expense-accounts #{(util/->entity-ref groceries)}
                                   :settings/expense-hints ["Hint 2"]))
              expected #:settings{:payment-methods #{(:id dining)}
                                  :expense-accounts #{(:id groceries)}
                                  :expense-hints ["Hint 2"]}]
          (is (= expected (ingestion-settings updated))
              "The result reflects the removals")
          (is (= expected (ingestion-settings (entities/find-by {:entity/name "Personal"})))
              "The removals persist when the entity is re-fetched"))))))

(defn- payee-rules
  [entity]
  (->> (get-in entity [:entity/settings :settings/payee-rules])
       (mapv #(update-in % [:payee-rule/account] :id))))

(dbtest update-payee-rules
  (with-context list-context
    (let [dining (find-account "Dining")
          groceries (find-account "Groceries")
          entity (entities/put
                   (assoc (find-entity "Personal")
                          :entity/settings
                          {:settings/payee-rules
                           [#:payee-rule{:pattern "KROGER*"
                                         :account groceries}
                            #:payee-rule{:pattern "*pizza*"
                                         :account (util/->entity-ref dining)}]}))
          expected [#:payee-rule{:pattern "KROGER*"
                                 :account (:id groceries)}
                    #:payee-rule{:pattern "*pizza*"
                                 :account (:id dining)}]]
      (is (= expected (payee-rules entity))
          "The rules are returned in order after the initial save")
      (is (= expected (payee-rules (entities/find-by {:entity/name "Personal"})))
          "The rules persist in order when the entity is re-fetched")
      (testing "a rule can be removed"
        (entities/put (update-in entity
                                 [:entity/settings :settings/payee-rules]
                                 (comp vec rest)))
        (is (= (rest expected)
               (payee-rules (entities/find-by {:entity/name "Personal"})))
            "The removal persists")))))

(dbtest payee-rule-accounts-must-belong-to-the-entity
  (with-context list-context
    (let [other (entities/put #:account{:entity (find-entity "Business")
                                        :type :expense
                                        :name "Rent"
                                        :commodity (find-commodity "USD")})]
      (assert-invalid (assoc (find-entity "Personal")
                             :entity/settings
                             {:settings/payee-rules
                              [#:payee-rule{:pattern "LANDLORD*"
                                            :account (util/->entity-ref other)}]})
                      {:entity/settings
                       {:settings/payee-rules
                        ["Payee rule accounts must belong to the entity"]}}))))

(dbtest a-payee-rule-must-have-a-pattern
  (with-context list-context
    (assert-invalid (assoc (find-entity "Personal")
                           :entity/settings
                           {:settings/payee-rules
                            [#:payee-rule{:pattern ""
                                          :account (util/->entity-ref (find-account "Dining"))}]})
                    {:entity/settings
                     {:settings/payee-rules
                      {0 {:payee-rule/pattern ["Pattern is required"]}}}})))

(dbtest set-and-clear-an-accent-color
  (with-context list-context
    (let [entity (entities/put (assoc (find-entity "Personal")
                                      :entity/settings
                                      {:settings/accent-color "#336699"}))]
      (is (= "#336699"
             (get-in (entities/find-by {:entity/name "Personal"})
                     [:entity/settings :settings/accent-color]))
          "The color persists when the entity is re-fetched")
      (entities/put (assoc-in entity
                              [:entity/settings :settings/accent-color]
                              nil))
      (is (nil? (get-in (entities/find-by {:entity/name "Personal"})
                        [:entity/settings :settings/accent-color]))
          "The color can be removed"))))

(dbtest accent-color-must-be-a-hex-color
  (with-context list-context
    (assert-invalid (assoc (find-entity "Personal")
                           :entity/settings
                           {:settings/accent-color "blue"})
                    {:entity/settings
                     {:settings/accent-color ["Accent color is invalid"]}})))

(dbtest delete-an-entity
  (with-context list-context
    (assert-deleted (find-entity "Personal"))))

(dbtest default-commodity-can-be-set-to-one-of-the-entitys-own-commodities
  (with-context list-context
    (let [usd (find-commodity "USD")
          updated (entities/put (assoc (find-entity "Personal")
                                       :entity/settings
                                       {:settings/default-commodity (util/->entity-ref usd)}))]
      (is (= (:id usd)
             (get-in updated [:entity/settings :settings/default-commodity :id]))
          "The entity is saved with the default commodity"))))

(dbtest default-commodity-cannot-belong-to-another-entity
  (with-context list-context
    (let [business (find-entity "Business")
          usd (find-commodity "USD")]
      (assert-invalid (assoc business
                             :entity/settings
                             {:settings/default-commodity (util/->entity-ref usd)})
                      {:entity/settings
                       {:settings/default-commodity
                        ["Default commodity must belong to the entity"]}}))))

(dbtest inventory-method-can-be-lifo
  (with-context entity-context
    (is (comparable? {:entity/settings {:settings/inventory-method :lifo}}
                     (entities/put (assoc (attributes)
                                        :entity/settings {:settings/inventory-method :lifo}))))))

(dbtest inventory-method-cannot-be-something-other-than-fifo-or-lifo
  (with-context entity-context
    (assert-invalid (assoc (attributes)
                           :entity/settings {:settings/inventory-method :not-valid})
                    {:entity/settings
                     {:settings/inventory-method
                      ["Inventory method must be fifo or lifo"]}})))

(dbtest budget-tags-order-is-preserved
  (with-context entity-context
    (let [entity (entities/put
                   (assoc (attributes)
                          :entity/settings
                          {:settings/budget-tags [:discretionary :tax :mandatory]}))]
      (is (= [:discretionary :tax :mandatory]
             (-> entity :entity/settings :settings/budget-tags))
          "The tags are returned in the order given")
      (is (= [:discretionary :tax :mandatory]
             (-> (entities/find-by {:entity/name "Personal"})
                 :entity/settings
                 :settings/budget-tags))
          "The order persists when the entity is re-fetched"))))

(dbtest a-budget-tag-can-be-removed
  (with-context entity-context
    (let [entity (entities/put
                   (assoc (attributes)
                          :entity/settings
                          {:settings/budget-tags [:discretionary :tax :mandatory]}))
          updated (entities/put
                    (assoc-in entity
                              [:entity/settings :settings/budget-tags]
                              [:tax]))]
      (is (= [:tax]
             (-> updated :entity/settings :settings/budget-tags))
          "The result no longer includes the removed tag")
      (is (= [:tax]
             (-> (entities/find-by {:entity/name "Personal"})
                 :entity/settings
                 :settings/budget-tags))
          "The removal persists when the entity is re-fetched"))))

(def ^:private purge-context
  (conj basic-context
        #:commodity{:entity "Personal"
                    :type :stock
                    :name "Apple, Inc."
                    :symbol "AAPL"
                    :exchange :nasdaq}
        #:price{:commodity "AAPL"
                :trade-date (t/local-date 2017 3 2)
                :value 12.34M}
        #:transaction{:transaction-date (t/local-date 2017 1 1)
                      :entity "Personal"
                      :description "Paycheck"
                      :debit-account "Checking"
                      :credit-account "Salary"
                      :quantity 1000M}
        #:image{:user "john@doe.com"
                :original-filename "receipt.jpg"
                :content-type "image/jpg"
                :content (io/file "fixtures/attachment.jpg")}
        #:attachment{:caption "Receipt"
                     :transaction [(t/local-date 2017 1 1) "Paycheck"]
                     :image "receipt.jpg"}
        #:budget{:name "2017"
                 :entity "Personal"
                 :start-date (t/local-date 2017 1 1)
                 :period [1 :month]
                 :items [#:budget-item{:account "Groceries"
                                       :periods (repeat 1 50M)}]}
        #:scheduled-transaction{:entity "Personal"
                                :description "Scheduled Paycheck"
                                :start-date (t/local-date 2017 1 1)
                                :date-spec {:day 1}
                                :period [1 :month]
                                :items [#:scheduled-transaction-item{:action :debit
                                                                     :account "Checking"
                                                                     :quantity 900M}
                                        #:scheduled-transaction-item{:action :credit
                                                                     :account "Salary"
                                                                     :quantity 900M}]}
        #:reconciliation{:account "Checking"
                         :end-of-period (t/local-date 2017 1 31)
                         :balance 1000M
                         :status :new
                         :items [[(t/local-date 2017 1 1) 1000M]]}
        #:grant{:entity "Personal"
                :user "jane@doe.com"
                :permissions {:account #{:index :show}}}
        #:lot{:account "Checking"
              :commodity "AAPL"
              :purchase-price 12.34M
              :shares-purchased 10M
              :shares-owned 10M
              :purchase-date (t/local-date 2017 3 2)}
        #:lot-note{:lots [["Checking" "AAPL" (t/local-date 2017 3 2)]]
                   :transaction-date (t/local-date 2017 3 2)
                   :memo "Note"}
        #:trade{:entity "Personal"
                :date (t/local-date 2017 4 1)
                :type :purchase
                :account "Checking" ; We wouldn't really by a stock from checking
                :commodity "AAPL"
                :shares 5M
                :value 500M}))

(dbtest purge-an-entity
  (with-context purge-context
    (let [entity (find-entity "Personal")
          image (find-image "receipt.jpg")
          business (find-entity "Business")
          scheduled-transaction (find-scheduled-transaction "Scheduled Paycheck")
          grant (find-grant ["Personal" "jane@doe.com"])
          lot (find-lot ["Checking" "AAPL" (t/local-date 2017 3 2)])
          lot-note (find-lot-note [(t/local-date 2017 3 2) "Note"])
          trade-lot (entities/find-by
                      #:lot{:account (util/->entity-ref (find-account "Checking"))
                            :commodity (util/->entity-ref (find-commodity "AAPL"))
                            :purchase-date (t/local-date 2017 4 1)})]
      (entities/purge! entity)

      (is (nil? (entities/find entity))
          "The entity itself is removed")
      (is (empty? (entities/select {:account/entity entity}))
          "The entity's accounts are removed")
      (is (empty? (entities/select {:commodity/entity entity}))
          "The entity's commodities are removed")
      (is (nil? (entities/find (find-price ["AAPL" (t/local-date 2017 3 2)])))
          "Prices for the entity's commodities are removed")
      (is (empty? (entities/select {:transaction/entity entity}))
          "The entity's transactions are removed")
      (is (nil? (entities/find (find-attachment "Receipt")))
          "Attachments on the entity's transactions are removed")
      (is (empty? (entities/select {:budget/entity entity}))
          "The entity's budgets are removed")
      (is (nil? (entities/find (find-budget-item ["2017" "Groceries"])))
          "The entity's budget items are removed")
      (is (nil? (entities/find scheduled-transaction))
          "The entity's scheduled transactions are removed")
      (is (nil? (entities/find (find-reconciliation ["Checking" (t/local-date 2017 1 31)])))
          "The entity's reconciliations are removed")
      (is (nil? (entities/find grant))
          "The entity's grants are removed")
      (is (nil? (entities/find lot))
          "The entity's lots are removed")
      (is (nil? (entities/find lot-note))
          "The entity's lot notes are removed")
      (is (nil? (entities/find trade-lot))
          "The lot created by a trade is removed")

      (is (some? (entities/find image))
          "A shared, user-owned image is not removed along with an attachment")

      (is (some? (entities/find business))
          "An unrelated entity belonging to the same user is not removed")
      (is (seq (entities/select {:account/entity business}))
          "An unrelated entity's accounts are not removed")
      (is (seq (entities/select {:commodity/entity business}))
          "An unrelated entity's commodities are not removed"))))
