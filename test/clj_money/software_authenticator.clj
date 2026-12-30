(ns clj-money.software-authenticator
  "Stands in for the browser and an authenticator in passkey tests, creating
  a real key pair and signing challenges with it. It takes the options JSON
  the server sends and returns the response JSON a browser would."
  (:require [jsonista.core :as json]
            [clj-money.base64 :as base64]
            [clj-money.bytes :as bytes]
            [clj-money.cbor :as cbor]
            [clj-money.es256 :as es256]))

(defn- cose-key
  "Returns the public key in the format WebAuthn uses, COSE, which has
  numbers for names"
  [key-pair]
  (let [{:keys [x y]} (es256/public-point key-pair)]
    (cbor/encode {1 2     ; key type: EC2
                  3 -7    ; algorithm: ES256
                  -1 1    ; curve: P-256
                  -2 x
                  -3 y})))

(defn- flags
  [{:keys [verified? attested]}]
  (bit-or 0x01                    ; the user was present
          (if verified? 0x04 0)
          (if attested 0x40 0)))  ; a new credential is included

(defn- authenticator-data
  [{:keys [rp-id sign-count attested] :as opts}]
  (bytes/concat (bytes/sha256 (bytes/from-string rp-id))
                [(flags opts)]
                (bytes/from-int32 sign-count)
                attested))

(defn- attested-credential
  [id key-pair]
  (bytes/concat (bytes/zeros 16) ; the authenticator's model, not disclosed
                (bytes/from-int16 (count id))
                id
                (cose-key key-pair)))

(defn- client-data
  [type challenge origin]
  (json/write-value-as-bytes {:type type
                              :challenge challenge
                              :origin origin
                              :crossOrigin false}))

(defn- public-key-options
  [options-json]
  (:publicKey (json/read-value options-json json/keyword-keys-object-mapper)))

(defn- response-json
  [credential-id response]
  (json/write-value-as-string {:id credential-id
                               :rawId credential-id
                               :type "public-key"
                               :clientExtensionResults {}
                               :response response}))

(defn create-credential
  "Returns [credential response-json] for the registration options. The
  credential is what the authenticator keeps to sign in with."
  [options-json & {:keys [origin verified?]
                   :or {verified? true}}]
  (let [{:keys [challenge rp user]} (public-key-options options-json)
        key-pair (es256/key-pair)
        id (bytes/random 16)
        encoded-id (base64/encode-url id)
        attestation {"fmt" "none"
                     "attStmt" {}
                     "authData" (authenticator-data
                                  {:rp-id (:id rp)
                                   :verified? verified?
                                   :sign-count 0
                                   :attested (attested-credential id key-pair)})}]
    [{:id encoded-id
      :user-handle (:id user)
      :key-pair key-pair}
     (response-json encoded-id
                    {:clientDataJSON (base64/encode-url
                                       (client-data "webauthn.create" challenge origin))
                     :attestationObject (base64/encode-url (cbor/encode attestation))
                     :transports ["internal"]})]))

(defn sign-in
  "Returns the response JSON for the sign-in options, signed with the
  credential"
  [{:keys [id user-handle key-pair]} options-json
   & {:keys [origin verified? sign-count]
      :or {verified? true
           sign-count 1}}]
  (let [{:keys [challenge rpId]} (public-key-options options-json)
        auth-data (authenticator-data {:rp-id rpId
                                       :verified? verified?
                                       :sign-count sign-count})
        client-data (client-data "webauthn.get" challenge origin)
        signature (es256/sign key-pair
                              (bytes/concat auth-data
                                            (bytes/sha256 client-data)))]
    (response-json id
                   {:clientDataJSON (base64/encode-url client-data)
                    :authenticatorData (base64/encode-url auth-data)
                    :signature (base64/encode-url signature)
                    :userHandle user-handle})))
