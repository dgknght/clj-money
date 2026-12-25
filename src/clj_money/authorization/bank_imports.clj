(ns clj-money.authorization.bank-imports
  (:require [clj-money.authorization :as authorization]
            [clj-money.entities.auth-helpers :refer [owner-or-granted?
                                                     entity-scope]]))

(defmethod authorization/allowed? [:bank-import ::authorization/manage]
  [bank-import action user]
  (owner-or-granted? bank-import user action))

(defmethod authorization/scope :bank-import
  [_ user action]
  (entity-scope :bank-import :account/entity user action))
