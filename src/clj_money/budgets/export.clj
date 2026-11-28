(ns clj-money.budgets.export
  "Renders a budget as CSV, grouped like the budget's details on the Budgets
  page (issue #425)"
  (:require [clojure.data.csv :as csv]
            [clojure.set :refer [intersection]]
            [clojure.string :as string]
            [dgknght.app-lib.core :refer [index-by]]
            [clj-money.accounts :refer [nest unnest]]
            [clj-money.budgets :as budgets]
            [clj-money.entities :as entities]))

(defn- fetch-accounts
  "Returns the entity's accounts, with their paths, indexed by id. A budget
  can have items for accounts of any type, e.g. a loan's principal"
  [{:budget/keys [entity]}]
  (->> (entities/select {:account/entity entity})
       nest
       unnest
       (index-by :id)))

(defn- grouping-tags
  "Returns the entity's budget tags when any of the budgeted accounts carries
  one of them, as the budget report does, so that a budget without tagged
  accounts is grouped by account type alone"
  [{:budget/keys [entity items]} accounts]
  (let [tags (budgets/tags (entities/find entity))
        tag-set (set tags)]
    (when (some #(seq (intersection tag-set
                                    (:account/user-tags
                                      (accounts (get-in % [:budget-item/account :id])))))
                items)
      tags)))

(defn- format-decimal
  "Formats the decimal with at least two decimal places, and as many more as
  it has significant digits, so it reads the same however it was stored"
  [d]
  (let [stripped (.stripTrailingZeros (bigdec d))]
    (.toPlainString (if (< (.scale stripped) 2)
                      (.setScale stripped 2)
                      stripped))))

(defn- value-row
  [caption periods total]
  (concat [caption]
          (map format-decimal periods)
          [(format-decimal total)]))

(defn- section-rows
  "Returns a caption row, a row for each item and a total row for a section
  with items, and a single row of values for a summary section, like the
  rows of the budget's details on the Budgets page"
  [{:budget-section/keys [caption items periods total]}]
  (if (seq items)
    (concat [[caption]]
            (map (fn [{:budget-section/keys [caption item total]}]
                   (value-row caption (:budget-item/periods item) total))
                 items)
            [(value-row (str "Total " caption) periods total)])
    [(value-row caption periods total)]))

(defn- header
  [{[period-count] :budget/period :as budget}]
  (concat ["Account"]
          (map #(budgets/period-description % budget)
               (range period-count))
          ["Total"]))

(defn- ->csv
  [rows]
  (with-out-str
    (csv/write-csv *out* rows)))

(defn file-name
  "Returns the name of the file the budget is exported to"
  [{:budget/keys [name]}]
  (str (-> name
           string/lower-case
           (string/replace #"[^a-z0-9]+" "-")
           (string/replace #"^-|-$" ""))
       "-budget.csv"))

(defn csv
  "Returns the budget, with its items, as a CSV string: a column for each
  period and the total, and the rows of each budget section"
  [budget]
  (let [accounts (fetch-accounts budget)
        sections (budgets/render budget
                                 {:find-account accounts
                                  :tags (grouping-tags budget accounts)})]
    (->csv (cons (header budget)
                 (mapcat section-rows sections)))))
