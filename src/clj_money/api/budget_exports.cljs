(ns clj-money.api.budget-exports
  (:require [clojure.core.async :as a]
            [cljs-http.client :as http]
            [dgknght.app-lib.notifications :as notify]
            [clj-money.state :refer [auth-token]]
            [clj-money.api :as api]))

(defn- file-name
  [{:keys [headers]}]
  (or (some->> (get headers "content-disposition")
               (re-find #"filename=\"([^\"]+)\"")
               second)
      "budget.csv"))

(defn export
  "Retrieves the budget as CSV and passes the response body, as a js/Blob,
  and its file name to on-success"
  [budget & {:keys [on-success callback]}]
  (a/go
    (let [{:keys [success status] :as res}
          (a/<! (http/get (api/path :budgets budget :export)
                          {:with-credentials? false
                           :response-type :blob
                           :headers {"Authorization" (str "Bearer " @auth-token)}}))]
      (if success
        (on-success (:body res) (file-name res))
        (notify/dangerf "Unable to export the budget (status %s)." status))
      (when callback (callback)))))
