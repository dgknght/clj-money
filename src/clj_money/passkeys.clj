(ns clj-money.passkeys
  "Registers passkeys and signs users in with them. Each takes two steps:

  1. The start function returns :options, the JSON the browser needs to ask
     the authenticator for a credential, and :pending, which holds the
     challenge the authenticator must sign.
  2. The finish function verifies the browser's response, also JSON, against
     the same :pending value.

  The caller keeps the pending value in between, where the user can't change
  it (see clj-money.api.passkeys). It's good for a few minutes.

  See clj-money.webauthn for the protocol. The config these functions take is
  the :passkeys configuration in clj-money.services."
  (:require [java-time.api :as t]
            [clj-money.entities :as entities]
            [clj-money.entities.passkeys]
            [clj-money.util :as util]
            [clj-money.webauthn :as webauthn]))

(def ^:private lifetime (t/minutes 5))

(defn- select-by-user
  [user]
  (entities/select {:passkey/user (util/->entity-ref user)}))

(defn- find-by-credential-id
  [credential-id]
  (entities/find-by {:passkey/credential-id credential-id}))

(defn- ->credential
  [{:passkey/keys [credential-id user-handle public-key signature-count]}]
  {:id credential-id
   :user-handle user-handle
   :public-key public-key
   :signature-count signature-count})

; A user's name, as far as WebAuthn is concerned, is their email address
(def ^:private credentials
  (reify webauthn/CredentialRepository
    (find-credential [_ id]
      (some-> (find-by-credential-id id)
              ->credential))
    (select-credentials [_ email]
      (when-let [user (entities/find-by {:user/email email})]
        (map ->credential (select-by-user user))))
    (find-username [_ user-handle]
      (some-> (entities/find-by {:passkey/user-handle user-handle})
              :passkey/user
              entities/find
              :user/email))))

(defn- relying-party
  [config]
  (assoc config :credentials credentials))

(defn- user-handle
  "Returns the random ID the user's authenticators know them by, which all
  of the user's passkeys share, creating one for the first passkey"
  [user]
  (or (:passkey/user-handle (first (select-by-user user)))
      (webauthn/random-user-handle)))

(defn- pend
  [request]
  {:request request
   :expires-at (t/to-millis-from-epoch (t/plus (t/instant) lifetime))})

(defn- expired?
  [{:keys [expires-at]}]
  (<= expires-at (t/to-millis-from-epoch (t/instant))))

(defn- usable?
  [pending response]
  (and pending
       (string? response)
       (not (expired? pending))))

(defn start-registration
  "Starts adding a passkey for the user, returning {:options json :pending map}"
  [config {:user/keys [email first-name last-name] :as user}]
  (let [{:keys [options request]} (webauthn/start-registration
                                    (relying-party config)
                                    {:handle (user-handle user)
                                     :username email
                                     :display-name (str first-name " " last-name)})]
    {:options options
     :pending (assoc (pend request) :user-id (str (:id user)))}))

(defn finish-registration
  "Verifies the browser's response and saves the passkey with the given
  name, returning it, or nil if the response isn't valid for the pending
  registration."
  [config {:keys [user name pending response]}]
  (when (and (usable? pending response)
             (= (str (:id user)) (:user-id pending)))
    (when-let [{:keys [id user-handle public-key signature-count]}
               (webauthn/finish-registration (relying-party config)
                                             (:request pending)
                                             response)]
      (entities/put
        #:passkey{:user (util/->entity-ref user)
                  :name name
                  :credential-id id
                  :public-key public-key
                  :user-handle user-handle
                  :signature-count signature-count
                  :created-at (t/instant)}))))

(defn start-authentication
  "Starts a sign-in, returning {:options json :pending map}. It isn't for any
  user in particular: the browser offers the passkeys it has for this site."
  [config]
  (let [{:keys [options request]} (webauthn/start-authentication
                                    (relying-party config))]
    {:options options
     :pending (pend request)}))

(defn finish-authentication
  "Verifies the browser's response, returning the user the passkey belongs
  to, or nil if the response isn't valid for the pending sign-in."
  [config {:keys [pending response]}]
  (when (usable? pending response)
    (when-let [{:keys [id signature-count]}
               (webauthn/finish-authentication (relying-party config)
                                               (:request pending)
                                               response)]
      (let [passkey (find-by-credential-id id)]
        (entities/put (assoc passkey
                             :passkey/signature-count signature-count
                             :passkey/last-used-at (t/instant)))
        (entities/find (:passkey/user passkey))))))
