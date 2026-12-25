(ns clj-money.ingestion.transactions
  "Asks a model to categorize the transactions imported from a bank
  download that neither a payee rule nor an earlier transaction could (see
  clj-money.bank-imports)"
  (:require [clojure.string :as str]
            [clj-money.ingestion.statements :as stmts]))

(defn account-options
  "Returns the account paths the model may choose from for the other side
  of the transactions imported into the account: the same ones offered for
  the lines of a statement"
  [entity account]
  (select-keys (stmts/account-options entity :account account)
               [:category-accounts]))

(defn schema
  "Returns a JSON schema describing the expected response, given the
  account options"
  [{:keys [category-accounts]}]
  {:type "object"
   :properties {:transactions
                {:type "array"
                 :items {:type "object"
                         :properties {:index {:type "integer"
                                              :description "The index of the transaction, as given"}
                                      :category (cond-> {:type "string"
                                                         :description "The account that best matches the other side of the transaction"}
                                                  (seq category-accounts) (assoc :enum category-accounts))}
                         :required ["index" "category"]}}}
   :required ["transactions"]})

(defn prompt
  "Returns the instructions for categorizing the transactions, which are
  sent after them (see contents)"
  [{{:settings/keys [expense-hints]} :entity/settings}]
  (let [base ["These are transactions downloaded from a bank, one per line: an index, the"
              "date, the description the bank gives, and the amount. A positive amount is"
              "money into the account, and a negative one money out of it."
              ""
              "For each transaction, give its *index* and the *category*: the account that"
              "best matches the other side of the transaction. The description is usually"
              "the name of a merchant or payer, often shortened, and may have a store"
              "number, a location or a reference code. Money out is most likely an expense,"
              "and money in most likely income or a transfer."]]
    (str/join "\n"
              (cond-> base
                (seq expense-hints) (into (concat [""
                                                   "When selecting an expense account, follow these guidelines:"]
                                                  (map #(format "- %s" %) expense-hints)))))))

(defn contents
  "Returns the transactions as text, {:text \"...\"}, one per line"
  [transactions]
  {:text (->> transactions
              (map (fn [{:keys [index transaction-date description amount]}]
                     (format "%s. %s | %s | %s"
                             index
                             transaction-date
                             description
                             (.toPlainString (bigdec amount)))))
              (str/join "\n"))})
