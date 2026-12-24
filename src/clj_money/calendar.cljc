(ns clj-money.calendar
  "The dates and daily spending shown by the transaction calendar
  (issue #37), which shows a month or a week at a time. Weeks start on
  Monday, as dates/first-day-of-the-week does."
  (:require #?(:clj [java-time.api :as t]
               :cljs [cljs-time.core :as t])
            #?(:cljs [goog.string :refer [format]])
            [clj-money.dates :as dates]
            [clj-money.decimal :as d]
            [clj-money.accounts :as acts]))

(def views
  "The calendar's views, with the period each shows"
  {:month {:label "Month" :period (t/months 1)}
   :week  {:label "Week"  :period (t/weeks 1)}})

(defn date-range
  "Returns the [start end] dates, inclusive, of the days shown by the view
  of the period containing the date. A month is shown in whole weeks, so it
  starts and ends with days of the months around it."
  [view date]
  (case view
    :week [(dates/first-day-of-the-week date)
           (dates/last-day-of-the-week date)]
    :month [(dates/first-day-of-the-week (dates/first-day-of-the-month date))
            (dates/last-day-of-the-week (dates/last-day-of-the-month date))]))

(defn weeks
  "Returns the days shown by the view of the period containing the date, as
  a vector of weeks of seven dates each"
  [view date]
  (let [[start end] (date-range view date)]
    (->> (dates/periodic-seq start end (t/days 1))
         (partition 7)
         (mapv vec))))

(defn shift
  "Returns the date moved by n of the view's periods (back, if n is
  negative). A month away from the 31st is the last day of that month."
  [view date n]
  (let [period (get-in views [view :period])]
    (if (neg? n)
      (reduce (fn [d _] (t/minus d period)) date (range (- n)))
      (reduce (fn [d _] (t/plus d period)) date (range n)))))

(defn date-key
  "The key of a date in the maps returned by by-date and daily-spending.
  Dates are keyed by their serialized form, as a ClojureScript date isn't
  hashed by its value."
  [date]
  (dates/serialize-local-date date))

(defn by-date
  "Groups the transactions by the date-key of their transaction dates"
  [transactions]
  (group-by (comp date-key :transaction/transaction-date) transactions))

(defn- expense-items
  "The transaction's items in expense accounts, with the accounts looked up
  in accounts-by-id. Items for accounts that aren't there are left out."
  [{:transaction/keys [items]} accounts-by-id]
  (keep (fn [{:transaction-item/keys [account] :as item}]
          (let [account (accounts-by-id (:id account))]
            (when (acts/expense? account)
              (assoc item :transaction-item/account account))))
        items))

(defn spending
  "Returns the amount spent in a transaction: the amount debited to expense
  accounts, less any amount credited to them, as by a refund. Items for
  accounts that aren't in accounts-by-id are ignored.

  Given tags, only the items in expense accounts with any of the tags
  count, unless none of the transaction's expense items has one, as when it
  was included for a tagged credit card account: then they all count."
  ([trx accounts-by-id]
   (spending trx accounts-by-id #{}))
  ([trx accounts-by-id tags]
   (let [items (expense-items trx accounts-by-id)
         tagged (when (seq tags)
                  (seq (filter (comp (acts/user-tagged? tags)
                                     :transaction-item/account)
                               items)))]
     (->> (or tagged items)
          (map acts/polarize-quantity)
          (reduce d/+ d/zero)))))

(defn daily-spending
  "Returns a map of the date-key of each date with transactions to the
  amount spent that day, counting the items spending does for the tags"
  ([transactions accounts-by-id]
   (daily-spending transactions accounts-by-id #{}))
  ([transactions accounts-by-id tags]
   (update-vals (by-date transactions)
                (fn [trxs]
                  (reduce d/+
                          d/zero
                          (map #(spending % accounts-by-id tags) trxs))))))

(defn tagged
  "Returns the transactions with an item in an account that has any of the
  tags, or all of them when there are no tags"
  [transactions accounts-by-id tags]
  (if (seq tags)
    (let [tagged? (acts/user-tagged? tags)]
      (filter (fn [{:transaction/keys [items]}]
                (some #(tagged? (accounts-by-id
                                  (get-in % [:transaction-item/account :id])))
                      items))
              transactions))
    transactions))

(defn- ->number
  [amount]
  #?(:clj (double amount)
     :cljs (.toNumber amount)))

(defn- abbreviate
  [n divisor suffix]
  (let [s (format "%.1f" (/ n divisor))]
    (str (if (re-find #"\.0$" s)
           (subs s 0 (- (count s) 2))
           s)
         suffix)))

(defn compact-amount
  "Formats an amount short enough to fit a day of the month view on a
  small screen: whole dollars, or thousands (k) or millions (M) to one
  decimal place, e.g. $19, $1.3k, $2M"
  [amount]
  (let [n (->number amount)
        a (Math/abs n)
        s (cond
            (< a 999.5)     (str (Math/round a))
            (< a 999950)    (abbreviate a 1000 "k")
            :else           (abbreviate a 1000000 "M"))]
    (str (when (neg? n) "-") "$" s)))

(defn intensity
  "Returns how much was spent, as a fraction (0 to 1) of the most spent in
  a day, for shading the day. A day with no spending, or with refunds that
  outweigh it, has none."
  [amount max-amount]
  (let [n (some-> amount ->number)
        m (some-> max-amount ->number)]
    (if (and n m (pos? n) (pos? m))
      (min 1 (/ n m))
      0)))
