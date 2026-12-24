(ns clj-money.system
  "Defines the Integrant system for the application.

  The system configuration is built from the application configuration
  (see clj-money.config), so the settings in env/*/config.edn, including
  :config/* references, are used unchanged."
  (:require [clojure.tools.logging :as log]
            [integrant.core :as ig]
            [clj-money.config :as config]
            [clj-money.db :as db]
            [clj-money.entities :as entities]
            [clj-money.entities.propagation :as prop]
            ; loads the implementations of prop/propagate, which must be
            ; loaded before a propagation subscription starts
            [clj-money.entities.ref]
            [clj-money.images :as images]
            [clj-money.monitor-cache :as monitor-cache]
            [clj-money.report-cache :as report-cache]
            [clj-money.progress :as progress]
            [clj-money.prices :as prices]
            [clj-money.services :as services]
            [clj-money.ingestion :as ingestion]
            [clj-money.ingestion.reader]
            [clj-money.ingestion.mail]
            [clj-money.ingestion.ref]
            [clj-money.web :as-alias web]
            [clj-money.web.handler]
            ; The ::web/server component is defined in clj-money.web.server,
            ; which requires this namespace, so it is loaded by init (via
            ; ig/load-namespaces) rather than required here.
            ; storage strategy implementations
            [clj-money.db.sql]
            [clj-money.db.datomic]
            [clj-money.images.sql]
            [clj-money.images.s3]
            [clj-money.progress.redis]))

(defmethod ig/init-key ::env
  [_ env]
  env)

(defn- port
  [env]
  (let [p (or (:port env) 3000)]
    (if (string? p)
      (parse-long p)
      p)))

(defn config
  "Returns the Integrant configuration map for the system, built from the
  given application configuration (defaults to clj-money.config/env)."
  ([] (config config/env))
  ([env]
   {::env env
    ::db/storage (db/active-config env)
    ::entities/publisher {}
    ::prop/subscription {:storage (ig/ref ::db/storage)
                         :publisher (ig/ref ::entities/publisher)}
    ::monitor-cache/cache (merge {:publisher (ig/ref ::entities/publisher)}
                                 (:monitor-cache env))
    ::report-cache/cache (merge {:publisher (ig/ref ::entities/publisher)}
                                (:report-cache env))
    ::images/storage (:image-storage env)
    ::prices/provider (:prices env)
    ::progress/tracker-factory (progress/active-config env)
    ::services/config (services/config env)
    ::ingestion/receipt-reader (:ingestion env)
    ::ingestion/statement-reader (:ingestion env)
    ::ingestion/transaction-categorizer (:ingestion env)
    ::ingestion/mail-poller (merge {:reader (ig/ref ::ingestion/receipt-reader)
                                    :services (ig/ref ::services/config)
                                    :storage (ig/ref ::db/storage)
                                    :publisher (ig/ref ::entities/publisher)
                                    :image-storage (ig/ref ::images/storage)}
                                   (:mail-poller env))
    ::web/handler {:env (ig/ref ::env)
                   :storage (ig/ref ::db/storage)
                   :publisher (ig/ref ::entities/publisher)
                   :image-storage (ig/ref ::images/storage)
                   :prices (ig/ref ::prices/provider)
                   :tracker-factory (ig/ref ::progress/tracker-factory)
                   :services (ig/ref ::services/config)
                   :receipt-reader (ig/ref ::ingestion/receipt-reader)
                   :statement-reader (ig/ref ::ingestion/statement-reader)
                   :transaction-categorizer (ig/ref ::ingestion/transaction-categorizer)
                   :monitor-cache (ig/ref ::monitor-cache/cache)
                   :report-cache (ig/ref ::report-cache/cache)}
    ::web/server {:handler (ig/ref ::web/handler)
                  :port (port env)}}))

(defn- halt-partial-system
  "Halts the components that had already started when the initialization
  failure e was thrown. A failure while halting is added to e as a
  suppressed exception, so that the original failure is the one reported."
  [^Throwable e]
  (when-let [sys (:system (ex-data e))]
    (log/error "System initialization failed, halting the components already started")
    (try
      (ig/halt! sys)
      (catch Throwable halt-e
        (log/error halt-e "Unable to halt the partially initialized system")
        (.addSuppressed e halt-e)))))

(defn- init*
  [f]
  (try
    (f)
    (catch clojure.lang.ExceptionInfo e
      (when (= ::ig/build-threw-exception (:reason (ex-data e)))
        (halt-partial-system e))
      (throw e))))

(defn init
  "Loads the namespaces for the keys in the given Integrant configuration
  (defaults to the full system configuration) and initializes the system.
  Pass a collection of keys to initialize only those keys and their
  dependencies.

  If a component fails to initialize, the components that had already
  started are halted and the failure is rethrown."
  ([] (init (config)))
  ([cfg]
   (ig/load-namespaces cfg)
   (init* #(ig/init cfg)))
  ([cfg ks]
   (ig/load-namespaces cfg ks)
   (init* #(ig/init cfg ks))))

(defn halt
  "Halts a running system."
  [system]
  (ig/halt! system))

(defn with-components*
  "Calls f with the storage, publisher, image storage and progress tracker
  factory of the given system bound. Components missing from the system (or a nil
  system) are left to their existing bindings."
  [system f]
  (binding [db/*storage* (or (::db/storage system) db/*storage*)
            entities/*publisher* (or (::entities/publisher system)
                                     entities/*publisher*)
            images/*storage* (or (::images/storage system) images/*storage*)
            progress/*tracker-factory* (or (::progress/tracker-factory system)
                                           progress/*tracker-factory*)]
    (f)))

(defmacro with-components
  "Evaluates body with the components of the given system bound.
  See with-components*."
  [system & body]
  `(with-components* ~system (fn [] ~@body)))

(defmacro with-system
  "Initializes only the given keys of the system (and their dependencies),
  evaluates body with the system bound to sym and its components bound (see
  with-components), and halts the system afterward.

    (with-system [sys [::db/storage]]
      (entities/select ...))

  An optional third binding element supplies the Integrant configuration,
  which defaults to (config)."
  [[sym ks cfg] & body]
  `(let [~sym (init ~(or cfg `(config)) ~ks)]
     (try
       (with-components ~sym ~@body)
       (finally
         (halt ~sym)))))
