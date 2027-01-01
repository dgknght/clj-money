(ns clj-money.views.receipts
  (:require [clojure.string :as string]
            [cljs.pprint :refer [pprint]]
            [goog.string :as gstr]
            [cljs-time.core :as t]
            [secretary.core :as secretary :include-macros true]
            [reagent.core :as r]
            [reagent.ratom :refer [make-reaction]]
            [dgknght.app-lib.web :refer [format-date
                                         format-decimal]]
            [dgknght.app-lib.dom :refer [set-focus]]
            [dgknght.app-lib.forms :as forms]
            [dgknght.app-lib.forms-validation :as v]
            [dgknght.app-lib.notifications :as notify]
            [dgknght.app-lib.bootstrap-5 :as bs]
            [clj-money.cached-accounts :as cached-accts]
            [clj-money.util :as util]
            [clj-money.icons :refer [icon
                                     icon-with-text]]
            [clj-money.state :refer [app-state
                                     current-entity
                                     accounts
                                     accounts-by-id
                                     +busy
                                     -busy]]
            [clj-money.accounts :refer [find-by-path]]
            [clj-money.receipts :as receipts]
            [clj-money.api.transactions :as trn]
            [clj-money.api.attachments :as atts]
            [clj-money.api.receipt-ingestions :as ri]
            [clj-money.pending-review :as pending-review]
            [clj-money.views.attachments :as atts-view]
            [clj-money.views.ingestion-settings :as ingestion-settings]
            [clj-money.views.recent-transactions :as recent-trx]))

(defn- clear-receipt-image
  [page-state]
  (some-> (get-in @page-state [:receipt-image :url]) js/URL.revokeObjectURL)
  (swap! page-state dissoc :receipt-image))

(defn- clear-ingestion
  "Stops following the read of a receipt image, and forgets the
  transaction created from it."
  [page-state]
  (swap! page-state dissoc :reading? :ingestion :ingested-receipt :rejection))

(defn- new-receipt
  [page-state]
  (clear-receipt-image page-state)
  (clear-ingestion page-state)
  (let [defaults (-> (get-in @page-state [:receipt])
                     (select-keys [:receipt/transaction-date
                                   :receipt/payment-account])
                     (update-in [:receipt/transaction-date] (fnil identity (t/today)))
                     (assoc :receipt/items [{}]))]
    (swap! page-state assoc :receipt defaults)
    (set-focus "transaction-date")))

(defn ->reused-fields
  "Extracts the payment account and line items from an existing transaction
  so a receipt can be pre-populated with them. The description and
  transaction date are left alone."
  [{:transaction/keys [items]}]
  (let [{:keys [debit] [credit] :credit} (group-by :transaction-item/action items)]
    {:receipt/payment-account (:transaction-item/account credit)
     :receipt/payment-memo (:transaction-item/memo credit)
     :receipt/items (mapv (fn [{:transaction-item/keys [account quantity memo]}]
                            #:receipt-item{:account account
                                           :quantity quantity
                                           :memo memo})
                          debit)}))

(defn- touched-account-ids
  [{:receipt/keys [payment-account items]}]
  (->> items
       (map :receipt-item/account)
       (cons payment-account)
       (filter identity)
       (map :id)
       distinct))

(defn- update-account-caches
  "Advances the transaction-date-range of every account touched by the
  receipt in the client-side accounts cache, so the Accounts view doesn't
  need a full refresh to see the new transaction."
  [receipt trx-date]
  (doseq [id (touched-account-ids receipt)]
    (when-let [account (@accounts-by-id id)]
      (cached-accts/push-transaction-date! account trx-date))))

(defn- save-transaction
  [page-state]
  (let [{:keys [receipt ingestion]} @page-state]
    (-> receipt
        receipts/->transaction
        ; saving a transaction read from a receipt image accepts it
        (cond-> ingestion (assoc :transaction/review-status :accepted))
        (trn/save
          :callback -busy
          :on-success (fn [trx]
                        (swap! page-state
                               update-in
                               [:transactions]
                               #(util/upsert-into (assoc trx :transaction/created-at (t/now))
                                                  {:sort-key :transaction/transaction-date}
                                                  %))
                        (update-account-caches receipt (:receipt/transaction-date receipt))
                        (when ingestion (pending-review/load-count))
                        (new-receipt page-state))))))

(defn- search-accounts []
  (fn [input callback]
    (callback (find-by-path input @accounts))))

(def ^:private description-search-months
  "How far back to look for transactions to offer in the description typeahead."
  3)

(def ^:private max-transactions-to-consider
  "The transactions API defaults to returning the *search-result-limit*
  most recent matches; the Recent Transactions table and the description
  typeahead both re-sort/limit whatever comes back on the client, so they
  need a much larger ceiling than that default -- generous enough to never
  affect normal usage, but still a real backstop rather than an unbounded
  fetch."
  1000)

(defn- search-transactions
  [input callback transactions]
  (let [term (string/lower-case input)]
    (->> transactions
         (filter #(-> %
                      (get-in [:transaction/description])
                      string/lower-case
                      (string/includes? term)))
         callback)))

(defn- ensure-blank-item
  [page-state]
  (let [{{:receipt/keys [items]} :receipt} @page-state]
    (when-not (some empty? items)
      (swap! page-state update-in [:receipt :receipt/items] conj {}))))

(defn- receipt-item-row
  [index receipt page-state]
  ^{:key (str "receipt-item-" index)}
  [:tr
   [:td [forms/typeahead-input
         receipt
         [:receipt/items index :receipt-item/account]
         {:search-fn (search-accounts)
          :find-fn (fn [account callback]
                     (callback (@accounts-by-id (:id account))))
          :on-change #(ensure-blank-item page-state)
          :caption-fn #(string/join "/" (:account/path %))}]]
   [:td [forms/decimal-input
         receipt
         [:receipt/items index :receipt-item/quantity]
         {:fraction-digits 2
          :on-accept #(ensure-blank-item page-state)}]]
   [:td [forms/text-input
         receipt
         [:receipt/items index :receipt-item/memo]
         {:on-change #(ensure-blank-item page-state)}]]])

(defn- reuse-trans
  [state transaction]
  ; The on-change will return the selected item when an item is selected
  ; and will return the simple text value if no item is selected
  (if (map? transaction)
    (-> state
        (dissoc :transaction-search)
        (update-in [:receipt] merge (->reused-fields transaction))
        (update-in [:receipt :receipt/items]
                   (fn [items]
                     (if (some empty? items)
                       items
                       (conj (vec items) {})))))
    state))

(defn- format-existing-trx
  [{:transaction/keys [transaction-date description value]}]
  (gstr/format "%s $%s %s"
               (format-date transaction-date)
               (format-decimal value)
               description))

(def ^:private ingestion-poll-interval
  "How long to wait, in milliseconds, between checks on the read of a
  receipt image."
  2000)

(defn- following?
  "Returns true if the page is still waiting on the specified ingestion."
  [page-state {:keys [id]}]
  (= id (get-in @page-state [:ingestion :id])))

(defn cancel-receipt
  "Discards the changes in the receipt form. A transaction read from a
  receipt image is restored as read, so the user can still accept or
  reject it. Otherwise, the receipt is cleared."
  [page-state]
  (if-let [ingested (:ingested-receipt @page-state)]
    (swap! page-state assoc :receipt ingested)
    (do
      (clear-receipt-image page-state)
      (clear-ingestion page-state)
      (swap! page-state update-in [:receipt] select-keys [:receipt/transaction-date]))))

(defn- load-ingested-receipt
  "Opens the transaction created from the receipt image in the form, for
  the user to review."
  [page-state {:receipt-ingestion/keys [transaction] :as ingestion}]
  (trn/get transaction
           :on-failure (fn [_] (clear-ingestion page-state))
           :on-success
           (fn [trx]
             (when (following? page-state ingestion)
               (let [receipt (-> trx
                                 receipts/<-transaction
                                 (update-in [:receipt/items] #(conj (vec %) {})))]
                 (swap! page-state #(-> %
                                        (dissoc :reading?)
                                        (assoc :ingestion ingestion
                                               :receipt receipt
                                               :ingested-receipt receipt)))
                 (set-focus "transaction-date"))))))

(defn- await-ingestion
  [page-state ingestion]
  (js/setTimeout
    (fn []
      (when (following? page-state ingestion)
        (ri/get ingestion
                :on-failure (fn [_] (clear-ingestion page-state))
                :on-success
                (fn [{:receipt-ingestion/keys [status error failure-reason] :as updated}]
                  (when (following? page-state updated)
                    (case status
                      (:rejected :complete)
                      (do
                        (load-ingested-receipt page-state updated)
                        (pending-review/load-count))

                      :failed
                      (do
                        (if (= :not-a-receipt failure-reason)
                          (notify/info "That isn't a receipt.")
                          (notify/dangerf "Unable to read the receipt: %s" error))
                        (clear-ingestion page-state))

                      (:processing :pending)
                      (do
                        (swap! page-state assoc :ingestion updated)
                        (await-ingestion page-state updated))

                      (do
                        (notify/dangerf "Unrecognized ingestion status: %s" (pr-str status))
                        (clear-ingestion page-state))))))))
    ingestion-poll-interval))

(defn start-reading
  "Withholds the form until the read of a receipt image is finished.
  Called as soon as an image is chosen, before it's resized, so the
  placeholders appear immediately rather than after the resize."
  [page-state]
  (clear-ingestion page-state)
  (swap! page-state assoc :reading? true))

(defn abandon-reading
  "Restores the form after an image that couldn't be read."
  [page-state]
  (clear-ingestion page-state)
  (notify/danger "Unable to read the image."))

(defn- ingest
  "Submits the receipt with create-fn, one of the functions that create a
  receipt-ingestion, to be read in the background, then waits for the
  transaction created from it. Calls on-response, if given, once the
  server has responded, whether or not it accepted the receipt."
  [page-state create-fn receipt & {:keys [on-response]
                                   :or {on-response (constantly nil)}}]
  (start-reading page-state)
  (+busy)
  (create-fn receipt
             :callback -busy
             :on-failure (fn [_]
                           (on-response)
                           (clear-ingestion page-state))
             :on-success (fn [ingestion]
                           (on-response)
                           (swap! page-state assoc :ingestion ingestion)
                           (await-ingestion page-state ingestion))))

(defn- ingest-receipt
  [page-state image]
  (when image
    (ingest page-state ri/create image)))

(defn- ingest-link
  "Reads the receipt at the first link in the text, which may be all of the
  message that holds the link"
  [page-state text & {:as opts}]
  (if-let [link (receipts/find-link text)]
    (do
      (swap! page-state dissoc :link)
      (ingest page-state ri/create-from-link link opts))
    (notify/danger "There's no link in that text.")))

(defn shared-text
  "Returns the text shared with the app from another one, like a text
  message, or nil if there is none. The installed app is opened with it in
  the query string, in the params named by share_target in manifest.json.
  Which one holds the link depends on the app it's shared from."
  [query-string]
  (let [params (js/URLSearchParams. query-string)]
    (->> ["url" "text" "title"]
         (keep #(.get params %))
         (remove string/blank?)
         (string/join "\n")
         not-empty)))

(defn- forget-shared-text
  "Removes the shared text from the address, so that reloading the page
  doesn't read the receipt again"
  []
  (.replaceState js/window.history nil "" js/window.location.pathname))

(defn- ingest-shared-text
  "Reads the receipt at the link shared with the app, if there is one. The
  link is left in the address until the server responds, so that it isn't
  lost if the user has to sign in first."
  [page-state]
  (when (and @current-entity
             (not (:reading? @page-state)))
    (when-let [text (shared-text js/window.location.search)]
      (if (receipts/find-link text)
        (ingest-link page-state text :on-response forget-shared-text)
        (do
          (forget-shared-text)
          (notify/danger "There's no link in the text you shared."))))))

(defn- show-image
  "Shows the chosen file while it's read, if it's an image"
  [page-state file]
  (when (string/starts-with? (.-type file) "image/")
    (swap! page-state assoc :receipt-image {:blob file
                                            :url (js/URL.createObjectURL file)})))

(defn- file-input
  "The hidden input whose file chooser, opened by the File button, reads
  the receipt in the chosen file, an email (an .eml file), a PDF, or an
  image, like a screenshot"
  [page-state]
  [:input.d-none
   {:id "receipt-file"
    :type :file
    :accept ".eml,message/rfc822,.pdf,application/pdf,image/jpeg,image/png,image/webp"
    :on-change (fn [e]
                 (let [target (.-target e)]
                   (when-let [file (some-> target .-files (aget 0))]
                     (show-image page-state file)
                     (ingest-receipt page-state {:blob file
                                                 :filename (.-name file)})
                     ; allow the same file to be chosen again
                     (set! (.-value target) ""))))}])

(defn- reject-transaction
  [page-state]
  (let [{:keys [ingestion] {:keys [reason]} :rejection} @page-state
        trx (:receipt-ingestion/transaction ingestion)]
    (+busy)
    (ri/reject ingestion
               reason
               :callback -busy
               :on-success (fn [_]
                             (swap! page-state
                                    update-in
                                    [:transactions]
                                    (partial remove #(util/id= trx %)))
                             (pending-review/load-count)
                             (new-receipt page-state)))))

(defn- rejection-form
  [page-state]
  (let [rejection (r/cursor page-state [:rejection])]
    (fn []
      (when @rejection
        [:form.mb-2 {:no-validate true
                     :on-submit (fn [e]
                                  (.preventDefault e)
                                  (v/validate rejection)
                                  (when (v/valid? rejection)
                                    (reject-transaction page-state)))}
         [forms/text-field rejection [:reason] {:caption "Reason for Rejecting"
                                                :validations #{::v/required}}]
         [:button.btn.btn-danger
          {:type :submit
           :title "Click here to delete the transaction read from the receipt."}
          (icon-with-text :x "Reject")]
         [:button.btn.btn-secondary.ms-2
          {:type :button
           :title "Click here to keep the transaction."
           :on-click #(swap! page-state dissoc :rejection)}
          (icon-with-text :arrow-left-short "Back")]]))))

(defn- placeholder-field
  [caption]
  [:div.mb-3
   [:label.form-label caption]
   [:div.form-control.placeholder-glow
    [:span.placeholder.col-6]]])

(defn- reading-placeholder
  "Stands in for the receipt form while the receipt image is read, so no
  other action can be taken until the transaction is ready."
  []
  [:div
   [placeholder-field "Transaction Date"]
   [placeholder-field "Description"]
   [placeholder-field "Payment Method"]
   [placeholder-field "Payment Memo"]
   [:div.placeholder-glow.mb-3
    (for [i (range 3)]
      ^{:key (str "placeholder-item-" i)}
      [:div.d-flex.mb-2
       [:span.placeholder.col-5.me-2]
       [:span.placeholder.col-3.me-2]
       [:span.placeholder.col-3]])]
   [:div.mb-2.d-flex.align-items-center.text-muted
    [bs/spinner {:size :small}]
    [:span.ms-2 "Reading the receipt..."]]])

(def ^:private ingestion-settings-id "receipts-ingestion-settings")

(defn- choosing-receipt?
  "Another receipt can't be chosen while one is read, or until the
  transaction read from it is accepted or rejected."
  [page-state]
  (let [{:keys [reading? ingestion]} @page-state]
    (not (or reading? ingestion))))

(defn- receipt-source
  "A tile that opens the file chooser of the hidden input with the given id"
  [input-id icon-id caption title]
  [:label.btn.receipt-source {:for input-id :title title}
   (icon icon-id :size :medium-large)
   [:span caption]])

(defn- link-source
  "A tile that shows or hides the form for a link to a receipt"
  [page-state]
  [:button.btn.receipt-source
   {:type :button
    :title "Click here to read a receipt from a link, like one in a text message."
    :on-click (fn [_]
                (if (:link @page-state)
                  (swap! page-state dissoc :link)
                  (do
                    (swap! page-state assoc :link {})
                    (set-focus "text"))))}
   (icon :link-45deg :size :medium-large)
   [:span "Link"]])

(defn- link-form
  [page-state]
  (let [link (r/cursor page-state [:link])]
    (fn []
      (when @link
        [:form.mb-3 {:no-validate true
                     :on-submit (fn [e]
                                  (.preventDefault e)
                                  (v/validate link)
                                  (when (v/valid? link)
                                    (ingest-link page-state (:text @link))))}
         [forms/text-field link [:text] {:caption "Link, or the message it's in"
                                         :validations #{::v/required}}]
         [:button.btn.btn-primary
          {:type :submit
           :title "Click here to read the receipt at this link."}
          (icon-with-text :check "Read")]]))))

(defn- receipt-sources
  "The tiles that start reading a receipt from a photo, a file or a link. Shown at
  the top of the page so they're in view without scrolling on a small
  screen."
  [page-state]
  (when (choosing-receipt? page-state)
    [:<>
     [:div.receipt-sources.mb-3
      [receipt-source
       "receipt-image" :camera-fill "Scan"
       "Click here to take or choose a photo of a receipt."]
      [receipt-source
       "receipt-file" :file-earmark-arrow-up "File"
       "Click here to choose a PDF, an image, or an email (.eml file) holding a receipt."]
      [link-source page-state]]
     [link-form page-state]
     [file-input page-state]
     ; reading starts as soon as an image is chosen, so the
     ; preview and buttons of the image input aren't needed
     [:div.d-none
      [forms/image-input
       page-state
       [:receipt-image]
       {:capture "environment"
        ; on-change waits for the resize, which can take
        ; several seconds for a photo taken with a phone
        :html {:on-input #(start-reading page-state)}
        :on-change #(ingest-receipt page-state %)
        ; large enough to keep the fine print on a receipt legible
        :resize {:max-dimension 2048
                 :on-error #(abandon-reading page-state)}}]]]))

(defn- form-header
  [page-state]
  [:div.d-flex.align-items-center.justify-content-between.mb-3
   [:h3.mb-0 "New Transaction"]
   (when (choosing-receipt? page-state)
     [ingestion-settings/toggle
      ingestion-settings-id
      (r/cursor page-state [:ingestion-settings])
      :class "btn-link text-body-secondary"])])

(defn- receipt-form
  [page-state]
  (let [receipt (r/cursor page-state [:receipt])
        item-count (make-reaction #(count (:receipt/items @receipt)))
        history (r/cursor page-state [:historical-transactions])
        total (make-reaction #(receipts/total @receipt))
        ; an unchanged transaction read from a receipt image is
        ; offered for acceptance
        reading? (r/cursor page-state [:reading?])
        ingestion (r/cursor page-state [:ingestion])
        accepting? (make-reaction #(let [{:keys [receipt ingested-receipt]} @page-state]
                                     (and ingested-receipt
                                          (= receipt ingested-receipt))))]
    (fn []
      (if @reading?
          [reading-placeholder]
          [:<>
           [:form {:no-validate true
                   :on-submit (fn [e]
                                (.preventDefault e)
                                (v/validate receipt)
                                (when (v/valid? receipt)
                                  (save-transaction page-state)))}
            [forms/date-field receipt [:receipt/transaction-date] {:validations #{::v/required}}]
            [forms/typeahead-field
             receipt
             [:receipt/description]
             {:mode :direct
              :validations #{::v/required}
              :caption "Description"
              :search-fn (fn [input callback]
                           (search-transactions input callback @history))
              ; shows the description when the form is mounted with one,
              ; as when a receipt image has been read
              :find-fn (fn [description callback]
                         (callback #:transaction{:description description}))
              :caption-fn :transaction/description
              :list-caption-fn format-existing-trx
              :on-change #(swap! page-state reuse-trans %)
              :value-fn :transaction/description}]
            [forms/typeahead-field
             receipt
             [:receipt/payment-account]
             {:validations #{::v/required}
              :caption "Payment Method"
              :search-fn (search-accounts)
              :find-fn (fn [account callback]
                         (callback (@accounts-by-id (:id account))))
              :caption-fn #(string/join "/" (:account/path %))}]
            [forms/text-field receipt [:receipt/payment-memo] {:caption "Payment Memo"}]
            [:table.table.table-borderless
             [:thead
              [:tr
               [:th "Category"]
               [:th "Amount"]
               [:th "Memo"]]]
             [:tbody
              (->> (range @item-count)
                   (map #(receipt-item-row % receipt page-state))
                   doall)]
             [:tfoot
              [:tr
               [:td.text-end {:col-span 2}
                (format-decimal @total)]]]]
            [:div.receipt-form-actions.mb-2
             (if @accepting?
               [:button.btn.btn-success
                {:type :submit
                 :title "Click here to accept the transaction read from the receipt."}
                (icon-with-text :check "Accept")]
               [:button.btn.btn-primary
                {:type :submit
                 :title "Click here to create this transaction."}
                (icon-with-text :check "Enter")])
             (if @accepting?
               [:button.btn.btn-danger
                {:type :button
                 :title "Click here to reject the transaction read from the receipt."
                 :on-click #(swap! page-state assoc :rejection {})}
                (icon-with-text :x "Reject")]
               [:button.btn.btn-secondary
                {:type :button
                 :title (if @ingestion
                          "Click here to discard your changes to the transaction read from the receipt."
                          "Click here to discard this receipt.")
                 :on-click (fn [_]
                             (cancel-receipt page-state)
                             (set-focus "transaction-date"))}
                (icon-with-text :x "Cancel")])]]
           [rejection-form page-state]]))))

(defn- receipt-image
  "Shows the receipt image while it's read, and then beside the transaction
  read from it, so the user can compare them."
  [page-state]
  (when-let [url (get-in @page-state [:receipt-image :url])]
    [:div.card
     [:div.card-header [:strong "Receipt"]]
     [:img.card-img-bottom {:src url
                            :alt "The receipt the transaction was read from"}]]))

(defn- load-attachments
  [page-state]
  (let [{:keys [attachments-item]} @page-state]
    (+busy)
    (atts/select {:attachment/transaction attachments-item}
                 :callback -busy
                 :on-success #(swap! page-state assoc :attachments %))))

(defn update-attachment-count
  "Applies f to the attachment count of the transaction in :transactions
  identified by trx."
  [state trx f]
  (update-in state
             [:transactions]
             (fn [transactions]
               (map (fn [t]
                      (if (util/id= trx t)
                        (update-in t [:transaction/attachment-count] (fnil f 0))
                        t))
                    transactions))))

(defn- post-result-row-drop
  [page-state trx]
  (fn [_created]
    (swap! page-state
           (fn [state]
             (-> state
                 (update-in [:result-row-styles] dissoc (:id trx))
                 (update-attachment-count trx inc))))))

(defn- pending-attachment-form
  [page-state]
  [atts-view/pending-attachment-form page-state
   :on-save-success (fn [{:keys [trx]} created]
                       ((post-result-row-drop page-state trx) created))])

(defn- result-row
  [{:keys [id] :transaction/keys [transaction-date description value attachment-count] :as trx} page-state]
  ^{:key (str "result-row-" id)}
  [:tr.align-middle
   (atts-view/drop-handlers page-state :result-row-styles id
                            {:trx trx
                             :attachment #:attachment{:transaction trx
                                                      :caption ""}})
   [:td (format-date transaction-date)]
   [:td description]
   [:td.text-end (format-decimal value)]
   [:td
    [:div.btn-group
     [:button.btn.btn-sm.btn-secondary
      {:title "Click here to edit this transaction."
       :on-click (fn []
                   (clear-receipt-image page-state)
                   (clear-ingestion page-state)
                   (swap! page-state assoc :receipt (receipts/<-transaction trx)))}
      (icon :pencil :size :small)]
     [:button.btn.btn-sm.btn-secondary
      {:title "Click here to view attachments for this transaction"
       :on-click (fn []
                   (swap! page-state assoc :attachments-item trx)
                   (load-attachments page-state))}
      (if ((some-fn nil? zero?) attachment-count)
        (icon :paperclip :size :small)
        [:span.badge.bg-info.text-dark attachment-count])]]]])

(def ^:private recent-options-id "receipts-recent-transactions-options")

(defn- results-table
  [page-state]
  [:<>
   [pending-attachment-form page-state]
   [recent-trx/table
    {:id recent-options-id
     :page-state page-state
     :items-path [:transactions]
     :row-fn #(result-row % page-state)
     :empty-message "No transactions entered on this date"}]])

(defn- load-transactions
  [page-state]
  (+busy)
  (trn/select {:include-items true
               :select-also ["created-at"]
               :limit max-transactions-to-consider
               :transaction/created-at [:>= (:filter-date @page-state)]}
              :callback -busy
              :on-success #(swap! page-state
                                  assoc
                                  :transactions %)))

(defn- load-historical-transactions
  "Loads the pool of transactions offered by the description typeahead,
  independent of the Recent Transactions table's 'Entered Since' filter."
  [page-state]
  (+busy)
  (trn/select {:include-items true
               :limit max-transactions-to-consider
               :transaction/transaction-date [:>= (t/minus (t/today)
                                                           (t/months description-search-months))]}
              :callback -busy
              :on-success #(swap! page-state
                                  assoc
                                  :historical-transactions
                                  %)))

(defn- index []
  (let [page-state (r/atom {:filter-date (t/today)
                            :recent-settings recent-trx/default-settings})
        attachments-item (r/cursor page-state [:attachments-item])
        reading? (r/cursor page-state [:reading?])
        ingested-receipt (r/cursor page-state [:ingested-receipt])]
    (new-receipt page-state)
    (load-transactions page-state)
    (load-historical-transactions page-state)
    (ingest-shared-text page-state)
    (add-watch page-state ::filter-date
               (fn [_ _ old new]
                 (when (not= (:filter-date old) (:filter-date new))
                   (load-transactions page-state))))
    (add-watch current-entity
               ::index
               (fn [_ _ previous current]
                 ; saving the entity's settings shouldn't reset the page
                 (when-not (util/id= previous current)
                   (swap! page-state
                          #(-> %
                               (dissoc :attachments-item :attachments)
                               (assoc :transactions [])))
                   (new-receipt page-state)
                   (load-transactions page-state)
                   (load-historical-transactions page-state)
                   ; the entity may not have been loaded when the page was
                   (ingest-shared-text page-state))))
    (fn []
      [:<>
       ; the bottom nav names the page on a small screen
       [:h1.mt-3.d-none.d-md-block "Receipts"]
       [:div.row.mt-3.mt-md-0
        [:div.col-md-6
         [form-header page-state]
         [receipt-sources page-state]
         [receipt-form page-state]
         [ingestion-settings/drawer
          ingestion-settings-id
          (r/cursor page-state [:ingestion-settings])]]
        ; when the columns stack on a small screen, separates the
        ; form's buttons from the table below them
        [:div.col-md-6.mt-4.mt-md-0
         (cond
           (or @reading? @ingested-receipt)
           [receipt-image page-state]

           @attachments-item
           [:<>
            [atts-view/attachments-card page-state
             :on-delete #(swap! page-state
                                update-attachment-count
                                (:attachment/transaction %)
                                dec)]
            [atts-view/attachment-form page-state]]

           :else
           [results-table page-state])]]])))

(secretary/defroute "/receipts" []
  (swap! app-state assoc :page #'index :active-nav :receipts))
