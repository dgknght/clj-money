(ns clj-money.db.datomic.tasks
  (:require [clojure.java.io :as io]
            [clojure.tools.logging :as log]
            [clojure.edn :as edn]
            [clojure.pprint :refer [pprint]]
            [config.core :refer [env]]
            [datomic.api :as d]))

(defn schema []
  (mapcat (comp edn/read-string
                slurp
                io/resource
                #(format "datomic/schema/%s.edn" %))
          ["entity"
           "user"
           "identity"
           "entity"
           "grant"
           "commodity"
           "price"
           "account"
           "attachment"
           "transaction"
           "transaction_item"
           "lot"
           "lot_note"
           "lot_item"
           "image"
           "import"
           "budget"
           "budget_item"
           "reconciliation"
           "scheduled_transaction"
           "invitation"
           "cli_login"
           "passkey"
           "receipt_ingestion"
           "statement_ingestion"
           "mailbox"
           "bank_import"
           "tx_meta"]))

(defn apply-schema
  ([] (apply-schema :datomic-peer))
  ([config-key]
   (let [{:as cfg
          :keys [db-name]} (get-in env [:db :strategies config-key])]
     (assert cfg (str "No datomic configuration found for " config-key))
     (try
       (apply-schema cfg
                     db-name)
       ; Passing true also shuts down the Clojure agents, which is only
       ; appropriate when running as a task, not when resetting a database
       ; in a running process (e.g. the test suite)
       (finally (d/shutdown true)))))
  ([{:keys [uri] :as cfg} {:keys [suppress-output?]}]
   {:pre [(:uri cfg)]}
   (try
     (log/info "creating the database...")
     (d/create-database uri)
     (log/info "database created.")
     (log/info "applying the schema...")
     (let [res @(d/transact (d/connect uri)
                            (schema))]
       (when-not suppress-output?
         (pprint {::transact-schema res})))
     (log/info "done applying the schema.")
     (catch Exception e
       (log/error e "error when applying the schema.")
       (throw e)))))
