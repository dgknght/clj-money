(ns clj-money.views.passkeys
  "The page where a user manages the passkeys they can sign in with"
  (:require [secretary.core :as secretary :include-macros true]
            [reagent.core :as r]
            [dgknght.app-lib.forms :as forms]
            [dgknght.app-lib.forms-validation :as v]
            [dgknght.app-lib.notifications :as notify]
            [dgknght.app-lib.web :refer [format-date-time]]
            [clj-money.api.passkeys :as passkeys]
            [clj-money.components :refer [button
                                          spinner]]
            [clj-money.icons :refer [icon]]
            [clj-money.state :refer [app-state +busy -busy]]
            [clj-money.util :refer [id=]]
            [clj-money.webauthn :as webauthn]))

(defn- load-passkeys
  [page-state]
  (+busy)
  (passkeys/select
    :callback -busy
    :on-success #(swap! page-state assoc :passkeys (vec %))))

(defn- save-passkey
  [page-state credential]
  (+busy)
  (passkeys/create
    (:passkey @page-state)
    credential
    :callback -busy
    :on-success (fn [created]
                  (swap! page-state #(-> %
                                         (update-in [:passkeys] (fnil conj []) created)
                                         (assoc :passkey {}))))))

(defn- create-passkey
  [page-state options]
  (+busy)
  (webauthn/create
    options
    :callback -busy
    :on-success #(save-passkey page-state %)
    :on-error notify/warning))

(defn- add-passkey
  [page-state]
  (+busy)
  (passkeys/start-registration
    :callback -busy
    :on-success #(create-passkey page-state (:options %))))

(defn- delete-passkey
  [passkey page-state]
  (when (js/confirm (str "Are you sure you want to delete the passkey \""
                         (:passkey/name passkey)
                         "\"? You won't be able to sign in with it."))
    (+busy)
    (passkeys/delete
      passkey
      :callback -busy
      :on-success (fn []
                    (swap! page-state update-in [:passkeys]
                           #(vec (remove (partial id= passkey) %)))))))

(defn- passkey-row
  [{:as passkey :passkey/keys [created-at last-used-at]} page-state]
  ^{:key (str "passkey-" (:id passkey))}
  [:tr
   [:td (:passkey/name passkey)]
   [:td (format-date-time created-at)]
   [:td (if last-used-at
          (format-date-time last-used-at)
          [:span.text-body-tertiary "Never"])]
   [:td.text-end
    [:button.btn.btn-sm.btn-danger
     {:type :button
      :on-click #(delete-passkey passkey page-state)
      :title "Click here to delete this passkey"
      :aria-label (str "Delete " (:passkey/name passkey))}
     (icon :x-circle :size :small)]]])

(defn- passkeys-table
  [page-state]
  (let [passkeys (r/cursor page-state [:passkeys])]
    (fn []
      [:table.table
       [:thead
        [:tr
         [:th "Name"]
         [:th "Added"]
         [:th "Last Used"]
         [:th]]]
       [:tbody
        (cond
          (seq @passkeys)
          (doall (map #(passkey-row % page-state) @passkeys))

          @passkeys
          [:tr [:td.text-body-tertiary {:col-span 4} "You don't have any passkeys"]]

          :else
          [:tr [:td {:col-span 4} [spinner]]])]])))

(defn- passkey-form
  [page-state]
  (let [passkey (r/cursor page-state [:passkey])]
    (fn []
      [:form {:no-validate true
              :on-submit (fn [e]
                           (.preventDefault e)
                           (v/validate passkey)
                           (when (v/valid? passkey)
                             (add-passkey page-state)))}
       [forms/text-field passkey [:passkey/name] {:validations #{::v/required}
                                                  :html {:max-length 100
                                                         :placeholder "e.g. Work laptop"}}]
       [button {:html {:type :submit
                       :class "btn-primary"
                       :title "Click here to add a passkey"}
                :icon :fingerprint
                :caption "Add a Passkey"}]])))

(defn- index []
  (let [page-state (r/atom {:passkey {}})]
    (load-passkeys page-state)
    (fn []
      [:div.mt-3
       [:h1 "Passkeys"]
       [:p
        "A passkey lets you sign in with your fingerprint, face or device PIN"
        " instead of your password."]
       [:div.row
        [:div.col-lg-8
         [passkeys-table page-state]]
        [:div.col-lg-4
         (if (webauthn/supported?)
           [passkey-form page-state]
           [:div.alert.alert-info
            "This browser can't create passkeys here. Passkeys need an"
            " up-to-date browser and a secure (https) connection."])]]])))

(secretary/defroute "/passkeys" []
  (swap! app-state assoc :page #'index :active-nav nil))
