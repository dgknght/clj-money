(ns clj-money.api.budget-exports
  "Serves a budget as a CSV file (issue #425); see clj-money.budgets.export"
  (:require [ring.util.response :as res]
            [dgknght.app-lib.api :as api]
            [clj-money.budgets.export :as export]
            [clj-money.entities :as entities]
            [clj-money.authorization :as auth :refer [+scope
                                                      authorize]]
            [clj-money.authorization.budgets]))

(defn- find-budget
  [{:keys [params authenticated]}]
  (some-> {:id (:id params)}
          (+scope :budget authenticated ::auth/manage)
          (entities/find-by :include #{:budget/items})
          (authorize ::auth/show authenticated)))

(defn- export
  [req]
  (if-let [budget (find-budget req)]
    (-> (export/csv budget)
        res/response
        (res/content-type "text/csv")
        (res/header "Content-Disposition"
                    (format "attachment; filename=\"%s\""
                            (export/file-name budget))))
    api/not-found))

(def routes
  ["budgets/:id/export" {:get {:handler export}}])
