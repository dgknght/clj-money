(ns clj-money.api.passkeys
  "Endpoints to manage the signed-in user's passkeys and to sign in with one.
  See clj-money.passkeys for the flow.

  The pending registration or sign-in is kept in the session cookie, which
  is encrypted, so the browser can't read or change it. Finishing removes it,
  whether or not it succeeds."
  (:require [dgknght.app-lib.api :as api]
            [clj-money.authorization
             :as auth
             :refer [+scope
                     authorize]]
            [clj-money.authorization.passkeys]
            [clj-money.entities :as entities]
            [clj-money.passkeys :as passkeys]
            [clj-money.web.auth :refer [make-token]]
            [clj-money.web.system :as system]))

(defn- config
  [req]
  (:passkeys (system/component req :services)))

(defn- ->response
  [passkey]
  (select-keys passkey [:id
                        :passkey/name
                        :passkey/created-at
                        :passkey/last-used-at]))

(defn- hold
  "Responds with the options for the browser, keeping the pending value in
  the session under the given key"
  [{:keys [options pending]} session-key {:keys [session]}]
  (assoc (api/response {:options options})
         :session (assoc session session-key pending)))

(defn- release
  "Removes the pending value from the session"
  [res session-key {:keys [session]}]
  (assoc res :session (dissoc session session-key)))

(defn- rejected
  [message]
  (api/response {:message message} 400))

(defn- index
  [{:keys [authenticated]}]
  (->> (entities/select (+scope {} :passkey authenticated))
       (sort-by :passkey/created-at)
       (mapv ->response)
       api/response))

(defn- start-registration
  [{:keys [authenticated] :as req}]
  (hold (passkeys/start-registration (config req) authenticated)
        ::registration
        req))

(defn- create
  [{:keys [authenticated params session] :as req}]
  (release
    (if-let [passkey (passkeys/finish-registration
                       (config req)
                       {:user authenticated
                        :name (:passkey/name params)
                        :pending (::registration session)
                        :response (:credential params)})]
      (api/creation-response (->response passkey))
      (rejected "the passkey could not be verified"))
    ::registration
    req))

(defn- delete
  [{:keys [authenticated params]}]
  (if-let [passkey (some-> params
                           (select-keys [:id])
                           (+scope :passkey authenticated ::auth/manage)
                           entities/find-by
                           (authorize ::auth/destroy authenticated))]
    (do
      (entities/delete passkey)
      (api/response))
    api/not-found))

(defn- start-authentication
  [req]
  (hold (passkeys/start-authentication (config req))
        ::authentication
        req))

(defn- authenticate
  [{:keys [params session] :as req}]
  (release
    (if-let [user (passkeys/finish-authentication
                    (config req)
                    {:pending (::authentication session)
                     :response (:credential params)})]
      (api/creation-response
        {:user user
         :auth-token (make-token user (:auth-secret (system/component req :services)))})
      (rejected "the passkey was not recognized"))
    ::authentication
    req))

(def routes
  [["passkey-registrations" {:post {:handler start-registration}}]
   ["passkeys"
    ["" {:get {:handler index}
         :post {:handler create}}]
    ["/:id" {:delete {:handler delete}}]]])

(def unauthenticated-routes
  [["passkey-authentications" {:post {:handler start-authentication}}]
   ["passkeys/authenticate" {:post {:handler authenticate}}]])
