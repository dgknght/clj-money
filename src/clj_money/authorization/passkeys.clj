(ns clj-money.authorization.passkeys
  "A passkey signs in as its user, so only that user can manage it."
  (:require [clj-money.util :refer [entity=]]
            [clj-money.authorization :as authorization]))

(defmethod authorization/allowed? [:passkey ::authorization/manage]
  [passkey _ user]
  (entity= user (:passkey/user passkey)))

(defmethod authorization/scope :passkey
  [_ user _action]
  {:passkey/user user})
