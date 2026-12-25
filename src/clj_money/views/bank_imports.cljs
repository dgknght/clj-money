(ns clj-money.views.bank-imports
  "The import page, /accounts/:id/import (see import-path), which imports
  the transactions in a file downloaded from the bank (OFX, QFX, QBO or
  CSV) into the account (issue #482). The file is uploaded and planned in
  the background. The plan shows what will happen to each transaction, and
  the user can choose the account of one that's new or uncategorized, or
  skip one that's new, before posting it. The payee rules, which place
  transactions before anything else, are edited in a drawer on the page."
  (:require [clojure.string :as string]
            [secretary.core :as secretary :include-macros true]
            [reagent.core :as r]
            [dgknght.app-lib.web :refer [format-date
                                         format-decimal]]
            [dgknght.app-lib.forms :as forms]
            [dgknght.app-lib.notifications :as notify]
            [dgknght.app-lib.bootstrap-5 :as bs]
            [clj-money.util :as util :refer [id=]]
            [clj-money.icons :refer [icon
                                     icon-with-text]]
            [clj-money.state :refer [app-state
                                     current-entity
                                     accounts
                                     accounts-by-id
                                     busy?
                                     +busy
                                     -busy]]
            [clj-money.accounts :refer [find-by-path]]
            [clj-money.cached-accounts :refer [fetch-accounts
                                               when-accounts-loaded]]
            [clj-money.pending-review :as pending-review]
            [clj-money.bank-import-plan :as plan]
            [clj-money.api.entities :as entities]
            [clj-money.api.bank-imports :as bi]))

(defn import-path
  "Returns the path of the page that imports a bank download into the
  account"
  [{:keys [id]}]
  (str "/accounts/" (js/encodeURIComponent id) "/import"))

(defn- account-page-path
  [{:keys [id]}]
  (str "/accounts/" (js/encodeURIComponent id)))

(def poll-interval
  "How long to wait, in milliseconds, between checks on the plan of an
  import"
  2000)

(defn- path-of
  [account]
  (string/join "/" (:account/path account)))

(defn- account-caption
  [{:keys [id]}]
  (some-> (@accounts-by-id id) path-of))

(defn- account-options
  "Returns the options for a typeahead that chooses one of the accounts
  that satisfy pred, storing a reference to it"
  [pred & {:as more}]
  (merge {:search-fn (fn [input callback]
                       (callback (find-by-path input (filter pred @accounts))))
          :find-fn (fn [ref callback]
                     (callback (@accounts-by-id (:id ref))))
          :caption-fn path-of
          :value-fn util/->entity-ref}
         more))

(defn- other-account?
  "Returns a predicate that's true of an account a transaction in the
  account can be posted against: any other account without children"
  [account]
  (fn [other]
    (and (not (id= account other))
         (not (:account/has-children? other)))))

;; Following the import

(defn- following?
  "Returns true if the page is still waiting on the import"
  [page-state {:keys [id]}]
  (= id (get-in @page-state [:import :id])))

(defn- show-plan
  [page-state {:bank-import/keys [plan] :as bank-import}]
  (swap! page-state assoc
         :import bank-import
         :edits (plan/edits plan)))

(defn- abandon
  [page-state]
  (swap! page-state dissoc :import :edits))

(defn- await-plan
  "Follows the import until it's planned"
  [page-state bank-import]
  (js/setTimeout
    (fn []
      (when (following? page-state bank-import)
        (bi/get bank-import
                :on-failure (fn [_] (abandon page-state))
                :on-success
                (fn [{:bank-import/keys [status error plan] :as updated}]
                  (when (following? page-state updated)
                    (case status
                      (:pending :processing)
                      (do
                        (swap! page-state assoc :import updated)
                        (await-plan page-state updated))

                      :ready
                      (show-plan page-state updated)

                      :failed
                      (if plan
                        (show-plan page-state updated)
                        (do
                          (notify/dangerf "Unable to plan the import: %s" error)
                          (abandon page-state)))

                      (do
                        (notify/dangerf "Unrecognized import status: %s" (pr-str status))
                        (abandon page-state))))))))
    poll-interval))

;; Uploading

(def ^:private column-fields
  [[:transaction-date "Transaction Date"]
   [:posted-date "Posted Date"]
   [:description "Description"]
   [:amount "Amount"]
   [:debit "Debit"]
   [:credit "Credit"]])

(defn- import-options
  [{:keys [fallback-account posted-date? invert? columns]}]
  (cond-> {}
    fallback-account (assoc :fallback-account fallback-account)
    posted-date? (assoc :date-basis :posted)
    invert? (assoc :invert? true)
    (seq columns) (assoc :columns (into {}
                                        (remove (comp string/blank? val))
                                        columns))))

(defn- upload
  [page-state]
  (let [{:keys [file account options]} @page-state]
    (swap! page-state assoc :import {:id ::uploading})
    (apply bi/create
           file
           account
           (mapcat identity
                   (assoc (import-options options)
                          :on-failure (fn [_] (abandon page-state))
                          :on-success (fn [created]
                                        (swap! page-state assoc :import created)
                                        (await-plan page-state created)))))))

(defn- choose-file
  "Keeps the file for the upload and, for a CSV file, the names of its
  columns, for the user to choose from"
  [page-state file]
  (swap! page-state #(-> %
                         (assoc :file file)
                         (dissoc :columns)))
  (when (and file (re-find #"(?i)\.csv$" (.-name file)))
    (-> (.text (.slice file 0 65536))
        (.then #(swap! page-state assoc :columns (plan/csv-columns %))))))

(defn- csv-columns
  "The fields for naming the columns of a CSV file that aren't found by
  their usual names"
  [page-state]
  (let [columns (:columns @page-state)
        items (cons ["" "Find it by its usual name"]
                    (map (juxt identity identity) columns))]
    [:fieldset.mb-3
     [:legend.fs-6 "CSV Columns"]
     [:p.form-text
      "The columns are found by their usual names. Choose the ones that
      aren't. A file has either an amount column, or debit and credit
      columns."]
     (->> column-fields
          (map (fn [[k caption]]
                 ^{:key (str "csv-column-" (name k))}
                 [forms/select-field
                  page-state
                  [:options :columns k]
                  items
                  {:caption caption}]))
          doall)]))

(defn- upload-form
  [page-state]
  (let [account (r/cursor page-state [:account])
        file (r/cursor page-state [:file])
        columns (r/cursor page-state [:columns])
        options (r/cursor page-state [:options])]
    (fn []
      [:form {:no-validate true
              :on-submit (fn [e]
                           (.preventDefault e)
                           (when @file
                             (upload page-state)))}
       [:div.mb-3
        [:label.form-label {:for "bank-file"} "File"]
        [:input.form-control
         {:id "bank-file"
          :type :file
          :accept ".ofx,.qfx,.qbo,.csv,text/csv"
          :on-change #(choose-file page-state (some-> % .-target .-files (aget 0)))}]
        [:div.form-text
         "An OFX, QFX, QBO or CSV file downloaded from the bank. Choose OFX,
         QFX or QBO if the bank offers it: they identify each transaction,
         so importing a file that overlaps an earlier one doesn't import a
         transaction twice."]]
       [:div.mb-3.position-relative
        [forms/typeahead-field
         options
         [:fallback-account]
         (account-options (other-account? @account)
                          :caption "Fallback Account"
                          :html {:placeholder "None"})]
        [:div.form-text
         "The account for the transactions that nothing else places. Without
         one, they're shown for you to choose an account, and those you
         don't aren't imported."]]
       [forms/checkbox-field options [:posted-date?] {:caption "Use the date the bank posted each transaction"}]
       [forms/checkbox-field options [:invert?] {:caption "Reverse the sign of each amount"}]
       (when (seq @columns)
         [csv-columns page-state])
       [:div.mt-3
        [:button.btn.btn-primary
         {:type :submit
          :disabled (nil? @file)
          :title "Click here to read the file and see what importing it will do."}
         (icon-with-text :upload "Import")]
        [:a.btn.btn-secondary.ms-2
         {:href (account-page-path @account)
          :title "Click here to return to the account."}
         (icon-with-text :x "Cancel")]]])))

;; The plan

(defn- post-import
  [page-state]
  (let [{:keys [import edits]} @page-state]
    (+busy)
    (bi/post import
             (plan/changes (:bank-import/plan import) edits)
             :callback -busy
             :on-success (fn [posted]
                           (show-plan page-state posted)
                           ; the posted transactions extend the accounts'
                           ; transaction date ranges, and some await review
                           (fetch-accounts)
                           (pending-review/load-count)))))

(defn- discard-import
  [page-state]
  (when (js/confirm "Are you sure you want to discard this import?")
    (+busy)
    (bi/delete (:import @page-state)
               :callback -busy
               :on-success #(abandon page-state))))

(def ^:private sources
  {:history "Earlier transaction"
   :model "Suggested"
   :fallback "Fallback"
   :user "You"})

(defn- source
  [{:keys [categorized-by rule]}]
  (if (= :rule categorized-by)
    (str "Rule: " (:payee-rule/pattern rule))
    (sources categorized-by)))

(defn- status-caption
  [{:keys [status]} {:keys [skip? account]}]
  (case status
    :new (if skip? "Skip" "New")
    :uncategorized (if account "New" "Needs an account")
    :duplicate "Already there"
    :posted "Posted"
    :skipped "Skipped"
    (some-> status name)))

(defn- plan-row
  [page-state account index {:keys [transaction-date description amount status] :as row}]
  (let [edits (r/cursor page-state [:edits])
        edit (get @edits index)
        editable? (and (plan/editable? row)
                       (not= :posted (get-in @page-state [:import :bank-import/status])))]
    ^{:key (str "bank-import-row-" index)}
    [:tr.align-middle
     {:class (when (or (#{:duplicate :skipped} status)
                       (:skip? edit))
               "text-body-secondary")}
     [:td.text-nowrap (format-date transaction-date)]
     [:td description]
     [:td.text-end (format-decimal amount)]
     [:td.position-relative
      (if editable?
        [forms/typeahead-input
         edits
         [index :account]
         (account-options (other-account? account)
                          :html {:id (str "bank-import-account-" index)
                                 :class "form-control-sm"
                                 :placeholder "Choose an account"
                                 :disabled (:skip? edit)})]
        (account-caption (:account row)))]
     [:td.d-none.d-md-table-cell (source row)]
     [:td.text-nowrap (status-caption row edit)]
     [:td.text-center
      (when (and editable? (= :new status))
        [:input.form-check-input
         {:type :checkbox
          :checked (boolean (:skip? edit))
          :title "Check here to leave this transaction out."
          :aria-label "Skip"
          :on-change #(swap! edits update-in [index :skip?] not)}])]]))

(defn- plan-summary
  [plan]
  (let [{:keys [new uncategorized duplicate posted skipped]} (plan/row-counts plan)]
    [:p.text-body-secondary
     (->> [[posted "posted"]
           [new "new"]
           [uncategorized "need an account"]
           [duplicate "already in the account"]
           [skipped "skipped"]]
          (filter first)
          (map (fn [[n caption]] (str n " " caption)))
          (string/join ", "))
     ". Transactions from an earlier transaction, a suggestion or the
     fallback account are posted for your review."]))

(defn- plan-table
  [page-state]
  (let [bank-import (r/cursor page-state [:import])
        account (r/cursor page-state [:account])]
    (fn []
      (let [{:bank-import/keys [plan status error]} @bank-import]
        [:<>
         (when (= :failed status)
           [:div.alert.alert-danger
            "Some transactions couldn't be posted: " error])
         [plan-summary plan]
         (if (empty? plan)
           [:p "The file has no transactions to import."]
           [:div.table-responsive
            [:table.table.table-hover
             [:thead
              [:tr
               [:th "Date"]
               [:th "Description"]
               [:th.text-end "Amount"]
               [:th "Account"]
               [:th.d-none.d-md-table-cell "Placed By"]
               [:th "Status"]
               [:th.text-center "Skip"]]]
             [:tbody
              (->> plan
                   (map-indexed #(plan-row page-state @account %1 %2))
                   doall)]]])
         (if (= :posted status)
           [:a.btn.btn-primary
            {:href (account-page-path @account)
             :title "Click here to see the account's transactions."}
            (icon-with-text :check "Done")]
           [:div
            [:button.btn.btn-primary
             {:type :button
              :disabled @busy?
              :title "Click here to post the new transactions."
              :on-click #(post-import page-state)}
             (icon-with-text :check (if (= :failed status) "Post the Rest" "Post"))]
            [:button.btn.btn-secondary.ms-2
             {:type :button
              :disabled @busy?
              :title "Click here to discard this import."
              :on-click #(discard-import page-state)}
             (icon-with-text :x "Discard")]])]))))

(defn- planning-indicator
  []
  [:div.d-flex.align-items-center
   [:div.spinner-border.spinner-border-sm.me-2 {:role :status}]
   [:span "Reading the file and placing its transactions..."]])

;; Payee rules

(defn- ->rules-draft
  "Returns the entity's payee rules for editing, keyed so that the fields
  of a rule stay with it when another is removed or moved"
  [entity]
  (let [rules (get-in entity [:entity/settings :settings/payee-rules])
        ks (mapv (fn [_] (random-uuid)) rules)]
    {:order ks
     :rules (zipmap ks rules)}))

(defn- <-rules-draft
  [{:keys [order rules]}]
  (->> order
       (map rules)
       (map #(update-in % [:payee-rule/pattern] (fnil string/trim "")))
       (remove (comp string/blank? :payee-rule/pattern))
       (filter :payee-rule/account)
       (mapv #(select-keys % [:payee-rule/pattern :payee-rule/account]))))

(defn- save-rules
  [draft]
  (let [updated (assoc-in @current-entity
                          [:entity/settings :settings/payee-rules]
                          (<-rules-draft @draft))]
    (+busy)
    (entities/save updated
                   :callback -busy
                   :on-success #(reset! current-entity updated))))

(defn- move
  "Moves the element at index by offset within the vector"
  [v index offset]
  (let [other (+ index offset)]
    (if (< -1 other (count v))
      (assoc v index (v other) other (v index))
      v)))

(defn- rule-row
  [draft index k]
  ^{:key (str "payee-rule-" k)}
  [:li.list-group-item
   [:div.d-flex.align-items-center
    [forms/text-input draft [:rules k :payee-rule/pattern]
     {:html {:placeholder "KROGER*"
             :aria-label "Pattern"
             :class "form-control-sm"}}]
    [:button.btn.btn-sm.btn-link
     {:type :button
      :title "Click here to check this rule earlier."
      :on-click #(swap! draft update-in [:order] move index -1)}
     (icon :arrow-up :size :small)]
    [:button.btn.btn-sm.btn-link
     {:type :button
      :title "Click here to check this rule later."
      :on-click #(swap! draft update-in [:order] move index 1)}
     (icon :arrow-down :size :small)]
    [:button.btn.btn-sm.btn-link.text-danger
     {:type :button
      :title "Click here to remove this rule."
      :on-click #(swap! draft (fn [d]
                                (-> d
                                    (update-in [:order] (fn [ks] (filterv (complement #{k}) ks)))
                                    (update-in [:rules] dissoc k))))}
     (icon :x :size :small)]]
   [:div.mt-1.position-relative
    [forms/typeahead-input
     draft
     [:rules k :payee-rule/account]
     (account-options (complement :account/has-children?)
                      :html {:id (str "payee-rule-account-" k)
                             :class "form-control-sm"
                             :placeholder "Account"})]]])

(defn- add-rule
  [draft]
  (let [k (random-uuid)]
    (swap! draft #(-> %
                      (update-in [:order] conj k)
                      (assoc-in [:rules k] {})))))

(defn- rules-toggle
  [id draft]
  [:button.btn.btn-secondary
   {:type :button
    :data-bs-toggle "offcanvas"
    :data-bs-target (str "#" id)
    :aria-controls id
    :title "Click here to change the payee rules, which place imported transactions."
    :on-click #(reset! draft (->rules-draft @current-entity))}
   (icon-with-text :funnel "Payee Rules")])

(defn- rules-drawer
  [id draft]
  [:div.offcanvas.offcanvas-end {:id id :tab-index -1}
   [:div.offcanvas-header
    [:h3 "Payee Rules"]
    [:button.btn-close.text-reset {:data-bs-dismiss "offcanvas"
                                   :aria-label "Close"}]]
   [:div.offcanvas-body
    (when @draft
      [:<>
       [:p.form-text
        "A transaction whose description matches a rule's pattern goes to
        the rule's account, and isn't posted for review. In a pattern, *
        matches any text and ? any one character, in any case, and the
        pattern must match the whole description. The first rule that
        matches is used. A rule with no pattern or account isn't saved.
        Rules apply to imports planned after they're saved."]
       (if-let [ks (seq (:order @draft))]
         [:ul.list-group.mb-2
          (->> ks
               (map-indexed #(rule-row draft %1 %2))
               doall)]
         [:p.text-body-secondary "There are no rules."])
       [:button.btn.btn-sm.btn-secondary
        {:type :button
         :title "Click here to add a rule."
         :on-click #(add-rule draft)}
        (icon-with-text :plus "Add Rule" :size :small)]
       [:div.mt-3
        [:button.btn.btn-primary
         {:type :button
          :data-bs-dismiss "offcanvas"
          :title "Click here to save these rules."
          :on-click #(save-rules draft)}
         (icon-with-text :check "Save")]
        [:button.btn.btn-secondary.ms-2
         {:type :button
          :data-bs-dismiss "offcanvas"
          :title "Click here to discard these changes."}
         (icon-with-text :x "Cancel")]]])]])

;; The page

(def ^:private rules-drawer-id "payee-rules-drawer")

(defn- index
  "The page, for the account with the id, which comes from the path, so
  it's a string"
  [account-id]
  (let [page-state (r/atom {:options {}})
        bank-import (r/cursor page-state [:import])
        account (r/cursor page-state [:account])
        rules-draft (r/atom nil)]
    (when-accounts-loaded
      #(swap! page-state assoc :account (some (fn [a]
                                                (when (= account-id (str (:id a))) a))
                                              @accounts)))
    (fn []
      [:div.mt-3
       [:div.d-flex.justify-content-between.align-items-start
        [:h1 "Import" (when @account
                        [:small.text-body-secondary.ms-2 (path-of @account)])]
        [rules-toggle rules-drawer-id rules-draft]]
       (cond
         (nil? @account)
         [:div.d-flex.justify-content-center (bs/spinner)]

         (nil? @bank-import)
         [upload-form page-state]

         (#{:ready :failed :posted} (:bank-import/status @bank-import))
         [plan-table page-state]

         :else
         [planning-indicator])
       [rules-drawer rules-drawer-id rules-draft]])))

;; A regex route, as on the accounts page, because secretary fails to
;; extract the params of a route like "/accounts/:id/import"
(secretary/defroute #"/accounts/([^/?#]+)/import" [id]
  (swap! app-state assoc
         :page #(vector index (js/decodeURIComponent id))
         :active-nav :accounts))
