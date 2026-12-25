(ns clj-money.entities.entities
  (:require [clojure.spec.alpha :as s]
            [clojure.pprint :refer [pprint]]
            [dgknght.app-lib.core :refer [assoc-if
                                          update-in-if
                                          present?]]
            [dgknght.app-lib.validation :as v]
            [clj-money.util :as util :refer [id=]]
            [clj-money.dates :as dates]
            [clj-money.entities :as entities]))

(defn- name-is-unique?
  [{:as entity :keys [id]}]
  (zero? (entities/count
           (-> entity
               (select-keys [:entity/name :entity/user])
               (assoc-if :id (when id [:!= id]))))))
(v/reg-spec name-is-unique? {:message "%s is already in use"
                             :path [:entity/name]})

(defn- default-commodity-belongs-to-entity?
  [{:as entity {:settings/keys [default-commodity]} :entity/settings}]
  (or (nil? default-commodity)
      (id= entity
           (:commodity/entity (entities/resolve-ref default-commodity)))))
(v/reg-spec default-commodity-belongs-to-entity?
            {:message "Default commodity must belong to the entity"
             :path [:entity/settings :settings/default-commodity]})

(defn- payee-rule-accounts-belong-to-entity?
  [{:as entity {:settings/keys [payee-rules]} :entity/settings}]
  (let [ids (->> payee-rules
                 (map (comp :id :payee-rule/account))
                 distinct)]
    (or (empty? ids)
        (let [accounts (entities/find-many ids)]
          (and (= (count ids) (count accounts))
               (every? #(id= entity (:account/entity %))
                       accounts))))))
(v/reg-spec payee-rule-accounts-belong-to-entity?
            {:message "Payee rule accounts must belong to the entity"
             :path [:entity/settings :settings/payee-rules]})

(s/def :entity/name (s/and string?
                     present?))
(s/def :entity/user ::entities/entity-ref)
(s/def :entity/price-date-range (s/nilable (s/tuple dates/local-date? dates/local-date?)))
(s/def :entity/transaction-date-range (s/nilable (s/tuple dates/local-date? dates/local-date?)))
(s/def :settings/monitored-accounts (s/coll-of ::entities/entity-ref :kind set?))
(s/def :settings/monitor-order (s/coll-of ::entities/id :kind vector?))
(s/def :settings/inventory-method #{:fifo :lifo})
(s/def :settings/default-commodity ::entities/entity-ref)
(s/def :settings/lt-capital-gains-account ::entities/entity-ref)
(s/def :settings/st-capital-gains-account ::entities/entity-ref)
(s/def :settings/lt-capital-loss-account ::entities/entity-ref)
(s/def :settings/st-capital-loss-account ::entities/entity-ref)
(s/def :settings/budget-tags (s/coll-of keyword? :kind vector?))
(s/def :settings/payment-methods (s/coll-of ::entities/entity-ref :kind set?))
(s/def :settings/expense-accounts (s/coll-of ::entities/entity-ref :kind set?))
(s/def :settings/expense-hints (s/coll-of string? :kind sequential?))
(s/def :payee-rule/pattern (s/and string? present?))
(s/def :payee-rule/account ::entities/entity-ref)
(s/def ::payee-rule (s/keys :req [:payee-rule/pattern
                                  :payee-rule/account]))
; Ordered: the first rule whose pattern matches a transaction's description
; chooses its account (see clj-money.bank-imports)
(s/def :settings/payee-rules (s/coll-of ::payee-rule :kind vector?))
(s/def :settings/accent-color (s/nilable (s/and string?
                                                #(re-matches #"#[0-9a-fA-F]{6}" %))))
(s/def :entity/settings (s/nilable
                          (s/keys :opt [:settings/inventory-method
                                        :settings/monitored-accounts
                                        :settings/monitor-order
                                        :settings/default-commodity
                                        :settings/budget-tags
                                        :settings/payment-methods
                                        :settings/expense-accounts
                                        :settings/expense-hints
                                        :settings/payee-rules
                                        :settings/accent-color])))

(s/def ::entities/entity (s/and (s/keys :req [:entity/name
                                              :entity/user]
                                        :opt [:entity/settings
                                              :entity/price-date-range
                                              :entity/transaction-date-range])
                                name-is-unique?
                                default-commodity-belongs-to-entity?
                                payee-rule-accounts-belong-to-entity?))

(defmethod entities/before-save :entity
  [entity]
  ; The rules are stored as data, not as refs the storage resolves, so keep
  ; only each account's id
  (update-in-if entity
                [:entity/settings :settings/payee-rules]
                (partial mapv #(update-in % [:payee-rule/account] util/->entity-ref))))
