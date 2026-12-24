(ns clj-money.views.transactions.calendar
  "Shows the transactions in a calendar, a month or a week at a time, with
  the amount spent each day, to help the user understand their spending
  habits (issue #37). The view and date are kept in the URL, so they're
  restored when the user comes back from a transaction.

  The transactions can be narrowed to those with an item in an account
  having any of a set of user tags (issue #477), which are kept in the URL
  too."
  (:require [clojure.string :as string]
            [secretary.core :as secretary :include-macros true]
            [reagent.core :as r]
            [accountant.core :as accountant]
            [reagent.format :refer [currency-format]]
            [cljs-time.core :as t]
            [dgknght.app-lib.web :refer [format-date]]
            [dgknght.app-lib.bootstrap-5 :as bs]
            [clj-money.state :refer [app-state
                                     accounts
                                     accounts-by-id
                                     +busy
                                     -busy]]
            [clj-money.dates :as dates]
            [clj-money.decimal :as d]
            [clj-money.calendar :as cal]
            [clj-money.icons :refer [icon]]
            [clj-money.views.transactions.page :as trx-page]
            [clj-money.api.transactions :as transactions]))

(def ^:private month-preview-count
  "The most transactions listed in a day of the month view. The rest are
  seen by opening the day's week."
  3)

(def ^:private day-names
  ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"])

(defn- calendar-path
  ([view date] (calendar-path view date #{}))
  ([view date tags]
   (str "/calendar?view=" (name view)
        "&date=" (dates/serialize-local-date date)
        (when (seq tags)
          (str "&tags="
               (->> tags
                    (map (comp js/encodeURIComponent name))
                    sort
                    (string/join ",")))))))

(defn- go-to
  [view date tags]
  (accountant/navigate! (calendar-path view date tags)))

(defn- parse-view
  [s]
  (let [view (keyword s)]
    (if (contains? cal/views view) view :month)))

(defn- parse-date
  [s]
  (or (when (and s (re-matches #"\d{4}-\d{2}-\d{2}" s))
        (dates/unserialize-local-date s))
      (dates/today)))

(defn- parse-tags
  [s]
  (if (seq s)
    (->> (string/split s #",")
         (remove string/blank?)
         (map keyword)
         set)
    #{}))

(defn- load-transactions
  [page-state]
  (let [{:keys [view date]} @page-state
        [start end] (cal/date-range view date)]
    (swap! page-state dissoc :transactions)
    (+busy)
    (transactions/select {:transaction/transaction-date [:between start end]
                          :include-items true}
                         :callback -busy
                         :on-success #(swap! page-state assoc :transactions %))))

(defn- title
  [view date]
  (case view
    :month (format-date date "MMMM yyyy")
    :week (let [[start end] (cal/date-range :week date)]
            (str (format-date start "MMM d")
                 " – "
                 (format-date end "MMM d, yyyy")))))

(defn- period-amounts
  "The amounts spent each day of the period, leaving out the days of the
  months around it shown in the month view"
  [view date daily-spending]
  (let [in-period? (if (= :month view)
                     #(= (t/month %) (t/month date))
                     (constantly true))]
    (->> (cal/weeks view date)
         (apply concat)
         (filter in-period?)
         (keep (comp daily-spending cal/date-key)))))

(defn- period-spending
  [view date daily-spending]
  (reduce d/+ d/zero (period-amounts view date daily-spending)))

(defn- max-spending
  [view date daily-spending]
  (reduce (fn [m a] (if (d/> a m) a m))
          d/zero
          (period-amounts view date daily-spending)))

(defn- toggle-tag
  "Adds the tag to the filter, or takes it away, and records the filter in
  the URL without reloading the transactions"
  [page-state tag]
  (let [{:keys [view date tags]} (swap! page-state
                                        update
                                        :tags
                                        #((if (% tag) disj conj) % tag))]
    (.replaceState js/history nil "" (calendar-path view date tags))))

(defn- tag-filter
  "A dropdown for choosing the account tags whose transactions are shown.
  It's left out when no account has a tag."
  [page-state]
  (let [all-tags (->> @accounts
                      (mapcat :account/user-tags)
                      set
                      (sort-by name))
        selected (:tags @page-state)]
    (when (seq all-tags)
      [:div.dropdown
       [:button.btn.dropdown-toggle
        {:type :button
         :class (if (seq selected) "btn-secondary" "btn-outline-secondary")
         :title "Click here to show only the transactions for accounts with certain tags."
         :data-bs-toggle :dropdown
         :data-bs-auto-close :outside
         :aria-expanded false}
        (icon :funnel :size :small)
        [:span.ms-1 (if (seq selected)
                      (string/join ", " (map name (sort-by name selected)))
                      "All accounts")]]
       [:ul.dropdown-menu.dropdown-menu-end
        (->> all-tags
             (map (fn [tag]
                    (let [id (str "calendar-tag-" (name tag))]
                      ^{:key id}
                      [:li
                       [:div.dropdown-item.form-check.mb-0
                        [:input.form-check-input.ms-0.me-2
                         {:type :checkbox
                          :id id
                          :checked (contains? selected tag)
                          :on-change #(toggle-tag page-state tag)}]
                        [:label.form-check-label {:for id} (name tag)]]])))
             doall)
        (when (seq selected)
          [:<>
           [:li [:hr.dropdown-divider]]
           [:li [:button.dropdown-item
                 {:type :button
                  :on-click (fn []
                              (doseq [tag selected]
                                (toggle-tag page-state tag)))}
                 "Show all accounts"]]])]])))

(defn- toolbar
  [page-state]
  (let [{:keys [view date tags]} @page-state]
  [:div.d-flex.flex-wrap.align-items-center.gap-2.mb-3
   [:div.btn-group {:role :group}
    [:button.btn.btn-outline-secondary
     {:type :button
      :title (str "Click here to see the previous " (name view) ".")
      :aria-label "Previous"
      :on-click #(go-to view (cal/shift view date -1) tags)}
     (icon :chevron-left :size :small)]
    [:button.btn.btn-outline-secondary
     {:type :button
      :title (str "Click here to see this " (name view) ".")
      :on-click #(go-to view (dates/today) tags)}
     "Today"]
    [:button.btn.btn-outline-secondary
     {:type :button
      :title (str "Click here to see the next " (name view) ".")
      :aria-label "Next"
      :on-click #(go-to view (cal/shift view date 1) tags)}
     (icon :chevron-right :size :small)]]
   [:h2.h4.mb-0.me-auto (title view date)]
   [tag-filter page-state]
   [:div.btn-group {:role :group}
    (->> cal/views
         (map (fn [[id {:keys [label]}]]
                ^{:key (str "calendar-view-" (name id))}
                [:button.btn
                 {:type :button
                  :class (if (= id view) "btn-secondary" "btn-outline-secondary")
                  :aria-pressed (= id view)
                  :title (str "Click here to see the calendar a "
                              (name id)
                              " at a time.")
                  :on-click #(go-to id date tags)}
                 label]))
         doall)]]))

(defn- spending-label
  [amount]
  (when (and amount (not (d/zero? amount)))
    [:span.badge.text-bg-danger {:title "Spent this day"}
     (currency-format amount)]))

(defn- transaction-link
  [{:transaction/keys [description value] :as trx}]
  ^{:key (str "calendar-transaction-" (:id trx))}
  [:li.text-truncate
   [:a.link-body-emphasis.link-underline-opacity-0
    {:href (trx-page/path trx)
     :title (str "Click here to view this transaction: "
                 description
                 " "
                 (currency-format value))}
    description]])

(defn- shading
  "Shades a day of the month by how much was spent, relative to the most
  spent in a day of the month"
  [amount max-spending]
  (let [i (cal/intensity amount max-spending)]
    (when (pos? i)
      {:background-color (str "rgba(var(--bs-danger-rgb), "
                              (+ 0.1 (* 0.5 i))
                              ")")})))

(defn- month-day
  "A day of the month view. On a small screen, the day shows the amount
  spent in short form, and tapping it lists its transactions below the
  grid. A larger screen shows the amount in full and the first few
  transactions."
  [date {:keys [anchor transactions daily-spending max-spending selected tags]}]
  (let [k (cal/date-key date)
        trxs (transactions k)
        spent (daily-spending k)
        more (- (count trxs) month-preview-count)
        in-month? (= (t/month date) (t/month anchor))]
    ^{:key (str "calendar-day-" k)}
    [:td {:class [(when-not in-month? "text-body-tertiary")
                  (when (dates/equal? date (dates/today)) "table-active")
                  (when (= k @selected) "calendar-selected")]
          :style (when in-month? (shading spent max-spending))
          :on-click #(reset! selected k)}
     [:div.d-flex.justify-content-between.align-items-start
      [:a.d-none.d-md-inline.link-body-emphasis.link-underline-opacity-0
       {:href (calendar-path :week date tags)
        :title "Click here to see this week."}
       (dates/day-of-month date)]
      [:span.d-md-none (dates/day-of-month date)]
      [:span.d-none.d-md-inline [spending-label spent]]]
     (when (and spent (not (d/zero? spent)))
       [:div.calendar-amount.d-md-none (cal/compact-amount spent)])
     [:ul.list-unstyled.small.mb-0.d-none.d-md-block
      (doall (map transaction-link (take month-preview-count trxs)))
      (when (pos? more)
        [:li [:a {:href (calendar-path :week date tags)
                  :title "Click here to see all of the transactions in this week."}
              (str "+" more " more")]])]]))

(defn- month-view
  [{:keys [anchor] :as data}]
  [:table.table.table-bordered.calendar-month
   [:thead
    [:tr
     (doall (map (fn [n]
                   ^{:key (str "calendar-day-name-" n)}
                   [:th.text-center
                    [:span.d-none.d-md-inline n]
                    [:span.d-md-none {:title n} (subs n 0 1)]])
                 day-names))]]
   [:tbody
    (->> (cal/weeks :month anchor)
         (map (fn [week]
                ^{:key (str "calendar-week-" (cal/date-key (first week)))}
                [:tr (doall (map #(month-day % data) week))]))
         doall)]])

(defn- week-transaction
  [{:transaction/keys [description value] :as trx}]
  ^{:key (str "calendar-transaction-" (:id trx))}
  [:a.list-group-item.list-group-item-action.d-flex.justify-content-between.gap-2
   {:href (trx-page/path trx)
    :title "Click here to view this transaction."}
   [:span.text-truncate description]
   [:span.text-nowrap (currency-format value)]])

(defn- selected-day
  "On a small screen, lists the transactions of the day tapped in the month
  view, as the days are too narrow to list them"
  [{:keys [transactions daily-spending selected]}]
  [:div.d-md-none
   (if-let [k @selected]
     (let [trxs (transactions k)
           spent (daily-spending k)]
       [:div.card
        [:div.card-header.d-flex.justify-content-between.align-items-center
         [:span (format-date (dates/unserialize-local-date k) "EEEE, MMMM d")]
         [spending-label spent]]
        (if (seq trxs)
          [:div.list-group.list-group-flush.small
           (doall (map week-transaction trxs))]
          [:div.card-body.small.text-body-tertiary "No transactions"])])
     [:p.small.text-body-secondary "Tap a day to see its transactions."])])

(defn- week-day
  [date {:keys [transactions daily-spending]}]
  (let [k (cal/date-key date)
        trxs (transactions k)]
    ^{:key (str "calendar-day-" k)}
    [:div.col-lg.mb-3
     [:div.card.h-100 {:class (when (dates/equal? date (dates/today)) "border-primary")}
      [:div.card-header.d-flex.justify-content-between.align-items-center
       [:span (format-date date "EEE M/d")]
       [spending-label (daily-spending k)]]
      (if (seq trxs)
        [:div.list-group.list-group-flush.small
         (doall (map week-transaction trxs))]
        [:div.card-body.small.text-body-tertiary "No transactions"])]]))

(defn- week-view
  [{:keys [anchor] :as data}]
  [:div.row.g-2
   (doall (map #(week-day % data) (first (cal/weeks :week anchor))))])

(defn- calendar
  [page-state]
  (let [{:keys [view date transactions tags]} @page-state]
    (if transactions
      (let [by-id (or @accounts-by-id {})
            transactions (cal/tagged transactions by-id tags)
            daily-spending (cal/daily-spending transactions by-id tags)
            data {:anchor date
                  :tags tags
                  :transactions (cal/by-date transactions)
                  :daily-spending daily-spending
                  :max-spending (max-spending view date daily-spending)
                  :selected (r/cursor page-state [:selected])}]
        [:<>
         [:p.text-body-secondary
          "Spent this " (name view) ": "
          [:strong (currency-format (period-spending view date daily-spending))]]
         (case view
           :month [:<>
                   [month-view data]
                   [selected-day data]]
           :week [week-view data])])
      [:div.d-flex.justify-content-center
       (bs/spinner)])))

(defn- index
  [{:keys [view date tags]}]
  (let [page-state (r/atom {:view (parse-view view)
                            :date (parse-date date)
                            :tags (parse-tags tags)})]
    (load-transactions page-state)
    (fn [_query-params]
      [:div.mt-3
       [:h1 "Calendar"]
       [toolbar page-state]
       [calendar page-state]])))

(secretary/defroute "/calendar" [query-params]
  (swap! app-state assoc
         :page #(vector index query-params)
         :active-nav :calendar))
