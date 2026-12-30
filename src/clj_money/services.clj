(ns clj-money.services
  "Configuration for the external services the application uses (mail,
  error reporting, auth tokens, OAuth providers and price quote APIs).

  The configuration is built from the application configuration and
  managed as the ::config Integrant component. It is passed to the functions
  that use it as an argument (see clj-money.web.system for how request
  handlers get it)."
  (:require [clojure.string :as string]
            [integrant.core :as ig]))

(defn- oauth-config
  "Returns the configuration for the OAuth providers that are enabled. A
  provider is enabled when it is listed in :oauth-providers and has a client
  ID. When :oauth-providers is not set, no provider is enabled."
  [env]
  (let [enabled (set (:oauth-providers env))]
    (->> {:google {:client-id (:google-client-id env)
                   :client-secret (:google-client-secret env)}
          :github {:client-id (:github-client-id env)
                   :client-secret (:github-client-secret env)}}
         (filter (fn [[provider {:keys [client-id]}]]
                   (and (enabled provider) client-id)))
         (into {}))))

(defn- passkey-config
  "Returns the identity of this site for passkeys (see clj-money.passkeys).
  The :id is the host without any port. A passkey only works with the ID it
  was created with, so changing :site-host orphans every existing passkey."
  [{:keys [site-protocol site-host application-name]}]
  {:id (some-> site-host (string/replace #":\d+\z" ""))
   :app-name application-name
   :origin (str site-protocol "://" site-host)})

(defn config
  "Returns the external service configuration from the given application
  configuration."
  [env]
  {:mailer {:enabled? (:mailer-enabled? env)
            :host (:mailer-host env)
            :from (:mailer-from env)
            :app-name (:application-name env)
            :site-url (str (:site-protocol env) "://" (:site-host env))}
   :honeybadger {:api-key (:honeybadger-api-key env)
                 :environment-name (if (:dev? env) "development" "production")}
   :auth-secret (:secret env)
   ; encrypts the passwords of the mailboxes checked for receipts
   :mailbox-encryption-key (:mailbox-encryption-key env)
   :oauth (oauth-config env)
   :passkeys (passkey-config env)})

(defmethod ig/init-key ::config
  [_ config]
  config)
