(ns clj-money.db.sql.bank-imports
  (:require [clj-money.db.sql :as sql]))

(defmethod sql/after-read :bank-import
  [bank-import]
  (update-in bank-import [:bank-import/status] keyword))
