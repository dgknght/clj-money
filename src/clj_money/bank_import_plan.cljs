(ns clj-money.bank-import-plan
  "Works with the plan of a bank import on the import page (see
  clj-money.bank-imports on the server for what a plan holds): the edits
  the user makes to it, and the changes they're posted as"
  (:require [clojure.string :as string]
            [clj-money.util :refer [id=]]))

(defn editable?
  "Returns true if the user can choose the account of the row: it's new, or
  nothing placed it"
  [{:keys [status]}]
  (contains? #{:new :uncategorized} status))

(defn edits
  "Returns the edits the user starts the plan with, by row index: the
  account of each row they can change"
  [plan]
  (->> plan
       (map-indexed vector)
       (filter (comp editable? second))
       (map (fn [[index {:keys [account]}]]
              [index {:account account}]))
       (into {})))

(defn changes
  "Returns the changes to post the plan with (see
  clj-money.api.bank-imports/post): a skip for each new row the user
  skipped, and the account for each row they put in another"
  [plan edits]
  (->> plan
       (map-indexed vector)
       (keep (fn [[index {:keys [status account] :as row}]]
               (let [edit (get edits index)]
                 (cond
                   (not (editable? row))
                   nil

                   (and (:skip? edit) (= :new status))
                   {:index index :skip? true}

                   (and (:account edit)
                        (not (and account (id= account (:account edit)))))
                   {:index index :account (select-keys (:account edit) [:id])}))))
       vec))

(defn- split-csv-line
  "Returns the fields of a line of CSV, in which a field may be quoted, and
  a quote within a quoted field doubled"
  [line]
  (loop [chars (seq line) field "" fields [] quoted? false]
    (if-let [[c & more] chars]
      (cond
        (and quoted? (= "\"" c) (= "\"" (first more)))
        (recur (rest more) (str field c) fields true)

        (= "\"" c)
        (recur more field fields (not quoted?))

        (and (not quoted?) (= "," c))
        (recur more "" (conj fields field) false)

        :else
        (recur more (str field c) fields quoted?))
      (conj fields field))))

(defn csv-columns
  "Returns the names of the columns in the CSV text, from its first line
  that isn't blank, for the user to choose from when the file's columns
  aren't found by their usual names"
  [text]
  (when-let [line (->> (string/split-lines (string/replace (or text "") #"\A\uFEFF" ""))
                       (remove string/blank?)
                       first)]
    (->> (split-csv-line line)
         (map string/trim)
         (remove string/blank?)
         vec)))

(defn row-counts
  "Returns the number of rows in the plan with each status"
  [plan]
  (frequencies (map :status plan)))
