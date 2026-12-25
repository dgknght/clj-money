(ns clj-money.api.bank-imports
  (:refer-clojure :exclude [get])
  (:require [clj-money.api :as api :refer [add-error-handler]]))

(def ^:private column-params
  {:transaction-date :transaction-date-column
   :posted-date :posted-date-column
   :description :description-column
   :amount :amount-column
   :debit :debit-column
   :credit :credit-column})

(defn- import-params
  [file {:keys [fallback-account date-basis invert? columns]}]
  (cond-> {:file [file (.-name file)]}
    fallback-account (assoc :fallback-account-id (str (:id fallback-account)))
    date-basis (assoc :date-basis (name date-basis))
    invert? (assoc :invert "true")
    (seq columns) (merge (update-keys columns column-params))))

(defn create
  "Uploads a file downloaded from the bank (OFX, QFX, QBO or CSV), given as
  a js/File, to import its transactions into the account, and starts
  planning the import. The response is the bank-import, which tracks the
  progress of the plan.

  Options:
    :fallback-account - the account for the transactions nothing else
                        categorizes
    :date-basis       - :posted to use the date the bank posted each
                        transaction
    :invert?          - true to reverse the sign of each amount
    :columns          - CSV only: the names of the columns, keyed by
                        :transaction-date, :posted-date, :description,
                        :amount, :debit and :credit"
  [file account & {:as opts}]
  (api/post-multipart (api/path :accounts account :bank-imports)
                      (import-params file opts)
                      (-> opts
                          (dissoc :fallback-account :date-basis :invert? :columns)
                          (add-error-handler "Unable to upload the bank file: %s"))))

(defn get
  "Retrieves the bank-import, to check on the progress of the plan"
  [{:keys [id]} & {:as opts}]
  (api/get (api/path :bank-imports id)
           {}
           (add-error-handler opts "Unable to retrieve the import: %s")))

(defn post
  "Posts the bank-import's plan, with the user's changes, each
  {:index 3 :account {:id 12}} or {:index 4 :skip? true}. The response is
  the bank-import, posted."
  [{:keys [id]} changes & {:as opts}]
  (api/post (api/path :bank-imports id :post)
            {:changes (vec changes)}
            (add-error-handler opts "Unable to post the import: %s")))

(defn delete
  "Discards the bank-import"
  [{:keys [id]} & {:as opts}]
  (api/delete (api/path :bank-imports id)
              (add-error-handler opts "Unable to delete the import: %s")))
