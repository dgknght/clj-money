(ns clj-money.entities.passkeys
  "A passkey (WebAuthn credential) a user can sign in with. The credential
  ID, public key and user handle are base64url encoded. See
  clj-money.passkeys."
  (:require [clojure.spec.alpha :as s]
            [dgknght.app-lib.core :refer [present?]]
            [clj-money.entities :as entities]))

(s/def :passkey/user ::entities/entity-ref)
(s/def :passkey/name (s/and string?
                            present?
                            #(<= (count %) 100)))
(s/def :passkey/credential-id (s/and string? present?))
(s/def :passkey/public-key (s/and string? present?))
(s/def :passkey/user-handle (s/and string? present?))
(s/def :passkey/signature-count nat-int?)
(s/def :passkey/created-at inst?)
(s/def :passkey/last-used-at (s/nilable inst?))

(s/def ::entities/passkey
  (s/keys :req [:passkey/user
                :passkey/name
                :passkey/credential-id
                :passkey/public-key
                :passkey/user-handle
                :passkey/signature-count
                :passkey/created-at]
          :opt [:passkey/last-used-at]))
