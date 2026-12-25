(ns clj-money.api.bank-imports
  "Imports the transactions in a file downloaded from a bank into an
  account (issue #482). The file is read when it's uploaded, and the import
  is planned in the background, as asking a model to categorize the
  transactions takes a while, so the client polls for the plan. Once the
  user has reviewed it, the plan is posted."
  (:require [clojure.string :as string]
            [dgknght.app-lib.api :as api]
            [dgknght.app-lib.core :refer [parse-bool
                                          present?]]
            [clj-money.authorization
             :as auth
             :refer [+scope
                     authorize]]
            [clj-money.util :as util :refer [id=]]
            [clj-money.entities :as entities]
            [clj-money.bank-files :as bank-files]
            [clj-money.bank-imports :as imports]
            [clj-money.web.system :as system]
            [clj-money.authorization.bank-imports]))

(defn- find-account
  "Returns the account, if it's visible to the user and, when an entity is
  given, belongs to it"
  [account-id user & [entity]]
  (some-> account-id
          (#(hash-map :id %))
          (+scope :account user)
          (entities/find-by :entity-type :account)
          (#(when (or (nil? entity)
                      (id= entity (:account/entity %)))
              %))))

(def ^:private column-params
  {:transaction-date-column :transaction-date
   :posted-date-column :posted-date
   :description-column :description
   :amount-column :amount
   :debit-column :debit
   :credit-column :credit})

(defn- parse-options
  [params]
  (let [columns (->> column-params
                     (keep (fn [[param k]]
                             (when-let [column (some-> (get params param) string/trim not-empty)]
                               [k column])))
                     (into {}))]
    (cond-> {}
      (= "posted" (some-> (:date-basis params) name)) (assoc :date-basis :posted)
      (parse-bool (:invert params)) (assoc :invert? true)
      (seq columns) (assoc :columns columns))))

(defn- unprocessable
  [message]
  (api/response {:message message} 422))

(defn- parse-file
  "Returns the transactions in the uploaded file, or a 422 response saying
  why it can't be read"
  [{:keys [tempfile]} params]
  (try
    {:transactions (bank-files/parse (slurp tempfile) (parse-options params))}
    (catch clojure.lang.ExceptionInfo e
      (if (= ::bank-files/invalid (::bank-files/error (ex-data e)))
        {:response (unprocessable (ex-message e))}
        (throw e)))))

(defn- create*
  [{:keys [authenticated params] :as req} account fallback]
  (let [{:keys [transactions response]} (parse-file (:file params) params)]
    (or response
        (let [bank-import (-> #:bank-import{:account (util/->entity-ref account)
                                            :status :pending}
                              (authorize ::auth/create authenticated)
                              entities/put)]
          ; asking a model to categorize the transactions takes a while, so
          ; the client polls for the plan
          (future (imports/process bank-import
                                   transactions
                                   :categorizer (system/component req :transaction-categorizer)
                                   :fallback-account fallback))
          (api/creation-response bank-import)))))

(defn- create
  [{{:keys [account-id fallback-account-id file]} :params
    :keys [authenticated]
    :as req}]
  (let [account (find-account account-id authenticated)
        fallback (when (present? fallback-account-id)
                   (some-> account
                           (#(find-account fallback-account-id
                                           authenticated
                                           (:account/entity %)))))]
    (cond
      (not account) api/not-found
      (and (present? fallback-account-id) (not fallback)) api/not-found
      (not (:tempfile file)) api/bad-request
      :else (create* req account fallback))))

(defn- find-and-authorize
  [{:keys [params authenticated]} action]
  (some-> params
          (select-keys [:id])
          (+scope :bank-import authenticated ::auth/manage)
          (entities/find-by :entity-type :bank-import)
          (authorize action authenticated)))

(defn- show
  [req]
  (if-let [bank-import (find-and-authorize req ::auth/show)]
    (api/response bank-import)
    api/not-found))

(defn- extract-change
  [{:keys [index account skip skip?]}]
  (cond-> {:index (if (string? index) (parse-long index) index)}
    (or (parse-bool skip?) (parse-bool skip)) (assoc :skip? true)
    account (assoc :account account)))

(defn- resolve-accounts
  "Returns the changes with each account looked up, or nil if one isn't an
  account of the import's entity that the user can see"
  [changes {:bank-import/keys [account]} user]
  (let [entity (when (some :account changes)
                 (:account/entity (entities/find account)))]
    (reduce (fn [result {:keys [account] :as change}]
              (if account
                (if-let [found (find-account (:id account) user entity)]
                  (conj result (assoc change :account found))
                  (reduced nil))
                (conj result change)))
            []
            changes)))

(defn- post
  "Posts the import's plan, with the changes the user made to it in
  :changes (see clj-money.bank-imports/post)"
  [{:keys [params authenticated] :as req}]
  (if-let [bank-import (find-and-authorize req ::auth/update)]
    (if-let [changes (resolve-accounts (map extract-change (:changes params))
                                       bank-import
                                       authenticated)]
      (try
        (api/response (imports/post bank-import :changes changes))
        (catch clojure.lang.ExceptionInfo e
          (if (= ::imports/invalid (::imports/error (ex-data e)))
            (unprocessable (ex-message e))
            (throw e))))
      (unprocessable "An account in the changes isn't one of the entity's accounts."))
    api/not-found))

(defn- delete
  [req]
  (if-let [bank-import (find-and-authorize req ::auth/destroy)]
    (do
      (entities/delete bank-import)
      (api/response))
    api/not-found))

(def routes
  [["accounts/:account-id/bank-imports" {:post {:handler create}}]
   ["bank-imports/:id" {:get {:handler show}
                        :delete {:handler delete}}]
   ["bank-imports/:id/post" {:post {:handler post}}]])
