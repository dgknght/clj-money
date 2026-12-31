(ns clj-money.reports.portfolio-aggregation
  "Turns the valued accounts returned by clj-money.reports.portfolio/report
  into the rows of the portfolio report. The accounts are the same however
  they are aggregated, so the client fetches them once and aggregates them
  again when the user selects another method."
  (:require #?(:clj [java-time.api :as t]
               :cljs [cljs-time.core :as t])
            [clj-money.accounts :refer [nest
                                        system-tagged?]]
            [clj-money.dates :as dates]
            [clj-money.decimal :as d]))

(defn- sum
  [f coll]
  (->> coll
       (map #(or (f %) d/zero))
       (reduce d/+ d/zero)))

(defn- gain-loss-percent
  "Returns the gain as a fraction of the cost basis, to 3 significant digits"
  [gain cost-basis]
  (if (d/< d/zero cost-basis)
    #?(:clj (with-precision 3 (/ gain cost-basis))
       :cljs (.toSignificantDigits (d// gain cost-basis) 3))
    d/zero))

(defn- lot-row
  [parent-ids]
  (fn [{:keys [id]
        :lot/keys [purchase-date
                   shares-purchased
                   shares-owned
                   value
                   cost-basis
                   gain]}]
    {:id id
     :report/caption (dates/format-local-date purchase-date)
     :report/parent-ids parent-ids
     :report/style :data
     :report/shares-purchased shares-purchased
     :report/shares-owned shares-owned
     :report/current-value value
     :report/cost-basis cost-basis
     :report/gain-loss gain
     :report/gain-loss-percent (gain-loss-percent gain cost-basis)}))

; A commodity row is captioned with its symbol, with its name as a tooltip
(defn- commodity-caption
  [{:commodity/keys [name symbol]}]
  {:report/caption symbol
   :report/tooltip name})

(defn- account-rows
  [{:account/keys [name
                   shares-purchased
                   shares-owned
                   total-value
                   cost-basis
                   value
                   commodity
                   gain
                   children
                   lots]
    :keys [id]
    :as account}
   depth
   parent-ids]
  (let [cost-basis (or cost-basis total-value)
        gain (or gain (d/- total-value cost-basis))
        child-depth (inc depth)
        child-parent-ids (conj parent-ids id)
        shared {:id id
                :report/caption name
                :report/parent-ids parent-ids
                :report/depth depth
                :report/cost-basis cost-basis
                :report/gain-loss gain
                :report/gain-loss-percent (gain-loss-percent gain cost-basis)
                :report/shares-purchased shares-purchased
                :report/shares-owned shares-owned
                :report/current-value total-value}]
    (if (system-tagged? account :trading)
      (concat [(assoc shared :report/style :header)
               {:id (str "cash-" id)
                :report/caption "Cash"
                :report/parent-ids child-parent-ids
                :report/style :subheader
                :report/depth child-depth
                :report/current-value value
                :report/cost-basis value
                :report/gain-loss d/zero}]
              (mapcat #(account-rows % child-depth child-parent-ids)
                      children))
      (cons (merge shared
                   {:report/style :subheader}
                   (commodity-caption commodity))
            (map (comp #(assoc % :report/depth child-depth)
                       (lot-row child-parent-ids))
                 lots)))))

(defn- by-account
  [accounts]
  (->> (nest accounts)
       (mapcat :accounts)
       (mapcat #(account-rows % 0 []))))

(defn- cash-rows
  [{:keys [id] :as commodity} accounts]
  (let [current-value (sum :account/value accounts)]
    (cons (merge (commodity-caption commodity)
                 {:id id
                  :report/parent-ids []
                  :report/style :header
                  :report/current-value current-value
                  :report/cost-basis current-value
                  :report/gain-loss d/zero
                  :report/gain-loss-percent d/zero})
          (map (fn [account]
                 {:id (:id account)
                  :report/caption (:account/name account)
                  :report/parent-ids [id]
                  :report/style :data
                  :report/current-value (:account/value account)})
               accounts))))

(defn- commodity-rows
  [accounts]
  (let [{:keys [id] :as commodity} (:account/commodity (first accounts))]
    (if (:commodity/default? commodity)
      (cash-rows commodity accounts)
      (let [current-value (sum :account/value accounts)
            ; An account without lots has no cost basis
            cost-basis (sum (some-fn :account/cost-basis :account/value)
                            accounts)
            gain (d/- current-value cost-basis)]
        (cons (merge (commodity-caption commodity)
                     {:id id
                      :report/parent-ids []
                      :report/style :header
                      :report/shares-purchased (sum :account/shares-purchased accounts)
                      :report/shares-owned (sum :account/shares-owned accounts)
                      :report/current-value current-value
                      :report/cost-basis cost-basis
                      :report/gain-loss gain
                      :report/gain-loss-percent (gain-loss-percent gain cost-basis)})
              (->> accounts
                   (mapcat :account/lots)
                   (sort-by :lot/purchase-date t/after?)
                   (map (lot-row [id]))))))))

(defn- commodity-sort-key
  [[{{:commodity/keys [name default?]} :account/commodity}]]
  [(if default? 0 1) name])

(defn- by-commodity
  [accounts]
  (->> accounts
       (group-by (comp :id :account/commodity))
       vals
       (sort-by commodity-sort-key)
       (mapcat commodity-rows)))

(defn- total-row
  [rows]
  (let [headers (filter #(= :header (:report/style %)) rows)
        cost-basis (sum :report/cost-basis headers)
        current-value (sum :report/current-value headers)
        gain-loss (d/- current-value cost-basis)]
    {:report/style :summary
     :report/caption "Total"
     :report/current-value current-value
     :report/cost-basis cost-basis
     :report/gain-loss gain-loss
     :report/gain-loss-percent (gain-loss-percent gain-loss cost-basis)}))

(defn aggregate
  "Given a method, :by-account or :by-commodity, and the valued accounts of
  the portfolio report, returns the rows of the report, ending with a total.

  Each row except the total has :report/parent-ids, the ids of the rows it's
  nested under, outermost first, so a client can collapse a row's children."
  [method accounts]
  (let [rows (case method
               :by-account (by-account accounts)
               :by-commodity (by-commodity accounts))]
    (conj (vec rows)
          (total-row rows))))
