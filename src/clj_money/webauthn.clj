(ns clj-money.webauthn
  "The server's side of the WebAuthn protocol
  (https://www.w3.org/TR/webauthn-3/), wrapping Yubico's library so that the
  rest of the app deals only in maps and strings. The browser's side is the
  ClojureScript namespace of the same name.

  Registering a credential and authenticating with one each take two steps:

  1. The start function returns :options, the JSON the browser needs to ask
     the authenticator for a credential, and :request, JSON that holds the
     challenge the authenticator must sign.
  2. The finish function verifies the browser's response, also JSON, against
     the same :request, returning nil if it's not valid.

  The relying party, which is the site, is a map of

    :id          - the host name that credentials are tied to
    :app-name    - the name to show the user
    :origin      - the URL the site is served from
    :credentials - the registered credentials, a CredentialRepository

  A credential is a map of :id, :user-handle, :public-key and
  :signature-count. The first three are base64url encoded.

  Authenticators are required to verify the user, e.g. with a fingerprint or
  a PIN, and credentials to be discoverable, so that a user can authenticate
  without saying who they are first."
  (:require [clojure.tools.logging :as log]
            [clj-money.base64 :as base64])
  (:import [java.security SecureRandom]
           [java.util Optional]
           [com.yubico.webauthn AssertionRequest
                                AssertionResult
                                FinishAssertionOptions
                                FinishRegistrationOptions
                                RegisteredCredential
                                RegistrationResult
                                RelyingParty
                                StartAssertionOptions
                                StartRegistrationOptions]
           [com.yubico.webauthn.data AuthenticatorSelectionCriteria
                                     ByteArray
                                     PublicKeyCredential
                                     PublicKeyCredentialCreationOptions
                                     PublicKeyCredentialDescriptor
                                     RelyingPartyIdentity
                                     ResidentKeyRequirement
                                     UserIdentity
                                     UserVerificationRequirement]
           [com.yubico.webauthn.exception AssertionFailedException
                                          RegistrationFailedException]))

(defprotocol CredentialRepository
  "Finds the credentials that have been registered"
  (find-credential [this id]
    "Returns the credential with the ID, or nil")
  (select-credentials [this username]
    "Returns the credentials of the user with the name")
  (find-username [this user-handle]
    "Returns the name of the user with the handle, or nil"))

(def ^:private random (SecureRandom.))

(defn random-user-handle
  "Returns a new ID for authenticators to know a user by"
  []
  (let [bytes (byte-array 32)]
    (.nextBytes ^SecureRandom random bytes)
    (base64/encode-url bytes)))

(defn- ->byte-array
  ^ByteArray [encoded]
  (ByteArray. (base64/decode-url encoded)))

(defn- <-byte-array
  [^ByteArray bytes]
  (base64/encode-url (.getBytes bytes)))

(defn- ->descriptor
  [{:keys [id]}]
  (.. (PublicKeyCredentialDescriptor/builder)
      (id (->byte-array id))
      build))

(defn- ->registered-credential
  [{:keys [id user-handle public-key signature-count]}]
  (.. (RegisteredCredential/builder)
      (credentialId (->byte-array id))
      (userHandle (->byte-array user-handle))
      (publicKeyCose (->byte-array public-key))
      (signatureCount (long signature-count))
      build))

(defn- ->java-repository
  [credentials]
  (reify com.yubico.webauthn.CredentialRepository
    (getCredentialIdsForUsername [_ username]
      (set (map ->descriptor (select-credentials credentials username))))
    (getUserHandleForUsername [_ username]
      (Optional/ofNullable
        (some-> (select-credentials credentials username)
                first
                :user-handle
                ->byte-array)))
    (getUsernameForUserHandle [_ handle]
      (Optional/ofNullable
        (find-username credentials (<-byte-array handle))))
    (lookup [_ id handle]
      (let [credential (find-credential credentials (<-byte-array id))]
        (Optional/ofNullable
          (when (= (<-byte-array handle)
                   (:user-handle credential))
            (->registered-credential credential)))))
    (lookupAll [_ id]
      (if-let [credential (find-credential credentials (<-byte-array id))]
        #{(->registered-credential credential)}
        #{}))))

(defn- ->java-relying-party
  ^RelyingParty [{:keys [id app-name origin credentials]}]
  (.. (RelyingParty/builder)
      (identity (.. (RelyingPartyIdentity/builder)
                    (id id)
                    (name app-name)
                    build))
      (credentialRepository (->java-repository credentials))
      (origins #{origin})
      build))

(defn- ->user-identity
  [{:keys [handle username display-name]}]
  (.. (UserIdentity/builder)
      (name username)
      (displayName display-name)
      (id (->byte-array handle))
      build))

(def ^:private authenticator-selection
  (.. (AuthenticatorSelectionCriteria/builder)
      (residentKey ResidentKeyRequirement/REQUIRED)
      (userVerification UserVerificationRequirement/REQUIRED)
      build))

(defn- parse
  "Reads the browser's response with the given function, which returns nil
  for a JSON null"
  [f response]
  (or (f response)
      (throw (IllegalArgumentException. "The response is empty"))))

(defmacro ^:private nil-if-rejected
  "Evaluates the body, returning nil if the browser's response can't be read
  or fails verification"
  [& body]
  `(try
     ~@body
     (catch RegistrationFailedException e#
       (log/warnf "Passkey registration failed: %s" (ex-message e#)))
     (catch AssertionFailedException e#
       (log/warnf "Passkey sign-in failed: %s" (ex-message e#)))
     (catch java.io.IOException e#
       (log/warnf "Unable to read the passkey response: %s" (ex-message e#)))
     (catch IllegalArgumentException e#
       (log/warnf "Invalid passkey response: %s" (ex-message e#)))))

(defn start-registration
  "Starts registering a credential for the user, a map of :handle, :username
  and :display-name, returning {:options json :request json}"
  [relying-party user]
  (let [options (.startRegistration
                  (->java-relying-party relying-party)
                  (.. (StartRegistrationOptions/builder)
                      (user (->user-identity user))
                      (authenticatorSelection ^AuthenticatorSelectionCriteria authenticator-selection)
                      build))]
    {:options (.toCredentialsCreateJson options)
     ; Only the browser needs the list of the user's existing credentials.
     ; Without it, the request is small enough for a cookie.
     :request (.. options
                  toBuilder
                  (excludeCredentials (Optional/empty))
                  build
                  toJson)}))

(defn- verify-registration
  ^RegistrationResult [relying-party request response]
  (.finishRegistration
    (->java-relying-party relying-party)
    (.. (FinishRegistrationOptions/builder)
        (request request)
        (response (parse #(PublicKeyCredential/parseRegistrationResponseJson ^String %)
                         response))
        build)))

(defn finish-registration
  "Verifies the browser's response, returning the new credential, or nil if
  the response isn't valid for the request"
  [relying-party request response]
  (let [request (PublicKeyCredentialCreationOptions/fromJson request)]
    (when-let [result (nil-if-rejected
                        (verify-registration relying-party request response))]
      {:id (<-byte-array (.. result getKeyId getId))
       :user-handle (<-byte-array (.. request getUser getId))
       :public-key (<-byte-array (.getPublicKeyCose result))
       :signature-count (.getSignatureCount result)})))

(defn start-authentication
  "Starts authenticating a user, returning {:options json :request json}. It
  isn't for any user in particular: the browser offers the credentials it
  has for this site."
  [relying-party]
  (let [request (.startAssertion
                  (->java-relying-party relying-party)
                  (.. (StartAssertionOptions/builder)
                      (userVerification UserVerificationRequirement/REQUIRED)
                      build))]
    {:options (.toCredentialsGetJson request)
     :request (.toJson request)}))

(defn- verify-authentication
  ^AssertionResult [relying-party request response]
  (.finishAssertion
    (->java-relying-party relying-party)
    (.. (FinishAssertionOptions/builder)
        (request (AssertionRequest/fromJson request))
        (response (parse #(PublicKeyCredential/parseAssertionResponseJson ^String %)
                         response))
        build)))

(defn finish-authentication
  "Verifies the browser's response, returning the :id and the new
  :signature-count of the credential that was used, or nil if the response
  isn't valid for the request"
  [relying-party request response]
  (when-let [result (nil-if-rejected
                      (verify-authentication relying-party request response))]
    (when (.isSuccess result)
      {:id (<-byte-array (.getCredentialId result))
       :signature-count (.getSignatureCount result)})))
