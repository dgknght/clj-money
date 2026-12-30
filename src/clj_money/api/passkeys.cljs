(ns clj-money.api.passkeys
  (:require [dgknght.app-lib.web :refer [path]]
            [clj-money.api :as api :refer [add-error-handler]]))

(defn select
  [& {:as opts}]
  (api/get (api/path :passkeys)
           {}
           (add-error-handler opts "Unable to retrieve the passkeys: %s")))

(defn start-registration
  "Gets the options the browser needs to create a passkey"
  [& {:as opts}]
  (api/post (api/path :passkey-registrations)
            {}
            (add-error-handler opts "Unable to add a passkey: %s")))

(defn create
  "Saves the passkey the browser created, given its response"
  [passkey credential & {:as opts}]
  (api/post (api/path :passkeys)
            (assoc (select-keys passkey [:passkey/name])
                   :credential credential)
            (add-error-handler opts "Unable to add the passkey: %s")))

(defn delete
  [passkey & {:as opts}]
  (api/delete (api/path :passkeys passkey)
              (add-error-handler opts "Unable to delete the passkey: %s")))

(defn start-authentication
  "Gets the options the browser needs to sign in with a passkey"
  [& {:as opts}]
  (api/post (path :oapi :passkey-authentications)
            {}
            (add-error-handler opts "Unable to sign in with a passkey: %s")))

(defn authenticate
  "Signs in, given the browser's response"
  [credential & {:as opts}]
  (api/post (path :oapi :passkeys :authenticate)
            {:credential credential}
            (add-error-handler opts "Unable to sign in with the passkey: %s")))
