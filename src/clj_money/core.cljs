(ns ^:figwheel-hooks clj-money.core
  (:require [clojure.string :as string]
            [cljs.pprint :refer [pprint]]
            [reagent.core :as r]
            [reagent.ratom :refer [make-reaction]]
            [reagent.cookies :as cookies]
            [reagent.dom.client :as rdc]
            [secretary.core :as secretary :include-macros true]
            [accountant.core :as accountant]
            [dgknght.app-lib.inflection :refer [humanize]]
            [dgknght.app-lib.forms :as forms]
            [dgknght.app-lib.bootstrap-5 :as bs]
            [dgknght.app-lib.notifications :as notify]
            [dgknght.app-lib.api :as api]
            [clj-money.state :as state :refer [app-state
                                               +busy
                                               -busy
                                               current-user
                                               current-entity
                                               auth-token]]
            [clj-money.util :as util]
            [clj-money.routes :refer [server-path? public-path?]]
            [clj-money.icons :refer [icon icon-with-text]]
            [clj-money.components :refer [accent-swatch]]
            [clj-money.views.entities]
            [clj-money.views.imports]
            [clj-money.views.commodities]
            [clj-money.views.accounts.page]
            [clj-money.views.transactions.page]
            [clj-money.views.transactions.search]
            [clj-money.views.transactions.calendar]
            [clj-money.views.users]
            [clj-money.views.invitations]
            [clj-money.views.cli-logins]
            [clj-money.views.passkeys]
            [clj-money.views.budgets]
            [clj-money.views.receipts]
            [clj-money.views.review]
            [clj-money.views.bank-imports]
            [clj-money.views.reconciliations.page]
            [clj-money.views.reconciliations.show]
            [clj-money.views.reports]
            [clj-money.views.scheduled]
            [clj-money.views.dashboard :as dashboard]
            [clj-money.views.bottom-nav :refer [bottom-nav]]
            [clj-money.views.command-palette :as palette :refer [command-palette]]
            [clj-money.nav :refer [navbar-items]]
            [clj-money.cached-accounts :refer [watch-entity]]
            [clj-money.api]
            [clj-money.app :as app :refer [fetch-entities]]
            [clj-money.api.users :as users]
            [clj-money.config :refer [env]]
            [clj-money.return-path :as return-path]
            [clj-money.otel :as otel]
            [clj-money.service-worker :as sw]))

(swap! forms/defaults assoc-in [::forms/decoration ::forms/framework] ::bs/bootstrap-5)
(swap! api/defaults assoc :extract-body :before)

(defn- not-found []
  [:div.mt-3
   [:h1 "Page Not Found"]
   [:p "The page you requested does not exist."]
   [:a.btn.btn-secondary {:href "/"} "Return home"]])


(defn- logout []
  (state/logout)
  (cookies/remove! :auth-token "/" nil)
  (accountant/navigate! "/login"))

(def authenticated-nav-items
  [{:id :accounts}
   {:id :budgets}
   {:id :reports
    :tool-tip "Click here to view reports"}
   {:id :calendar
    :tool-tip "Click here to see transactions in a calendar"}
   {:id :search
    :icon :search
    :tool-tip "Click here to search transactions"}
   {:id :receipts
    :group :activity
    :tool-tip "Click here to enter receipts"}
   {:id :reconciliations
    :group :activity
    :tool-tip "Click here to reconcile an account or upload a statement"}
   {:id :review
    :group :activity
    :tool-tip "Click here to review the transactions read from receipts and statements"}
   {:id :scheduled
    :group :activity
    :tool-tip "Click here to manage schedule transactions"}
   {:id :commodities
    :group :setup}
   {:id :imports
    :group :setup
    :path "/imports"}
   {:id :entities
    :group :setup
    :path "/entities"}
   {:id :users
    :group :setup
    :tool-tip "Click here to manage users"
    :required-role :admin}])

(def unauthenticated-nav-items
  [{:id :login
    :path "/login"
    :tool-tip "Click here to sign into the system"}])

(defn- default-nav-item
  [{:keys [id]} active-nav]
  {:infered-label (humanize id)
   :path (str "/" (name id))
   :active? (= id active-nav)
   :tool-tip (str "Click here to manage "
                  (humanize id)
                  ".")})

(defn- authorized?
  [{:user/keys [roles]}]
  (fn [{:keys [required-role]}]
    (or (nil? required-role)
        ((or roles {}) required-role))))

(defn- nav-items
  [active-nav current-user current-entity]
  (if current-user
    (let [entity-filter (if current-entity
                          (constantly true)
                          (some-fn :path :nav-fn))]
      (->> authenticated-nav-items
           (filter (every-pred entity-filter
                               (authorized? current-user)))
           (map #(merge (default-nav-item % active-nav) %))))
    (->> unauthenticated-nav-items
         (map #(merge (default-nav-item % active-nav) %)))))

(defn- theme-toggle []
  (let [dark? (= "dark" @state/theme)]
    [:button.btn.btn-sm.btn-outline-secondary.ms-2
     {:on-click (fn [_] (swap! state/theme #(if (= "dark" %) "light" "dark")))
      :title (if dark? "Switch to light mode" "Switch to dark mode")}
     (icon (if dark? :sun :moon) :size :small)]))

(defn- with-badge-label
  "The dropdown toggle doesn't show a badge, so a dropdown with one gets
  it in its label instead"
  [{:keys [children badge badge-class label] :as item}]
  (if (and (seq children) badge)
    (assoc item :label [:<>
                        label
                        [:span.badge.ms-1 {:class badge-class} badge]])
    item))

(defn navbar
  "Renders the navbar. With :bottom-nav?, small screens get their nav items
  from the bottom tab bar, so the navbar keeps only the brand, the entity and
  the profile menu."
  [items entity {:keys [profile-photo-url authenticated? bottom-nav?]}]
  [:nav.navbar.navbar-expand-lg.bg-body-tertiary.d-print-none
   (when-let [color (get-in entity [:entity/settings :settings/accent-color])]
     {:class "entity-accented"
      :style {:border-bottom-color color}})
   [:div.container
    [:a.navbar-brand {:href "/"}
     [:img {:src "/images/logo.svg"
            :alt "abacus logo"
            :width 24
            :height 24}]]
    (when entity
      [:a.navbar-brand.d-flex.align-items-center
       {:data-bs-toggle "offcanvas"
        :data-bs-target "#entity-selection"
        :role :button
        :aria-controls "entity-selection"}
       (accent-swatch entity)
       (:entity/name entity)])
    [:button.navbar-toggler {:type :button
                             :class (when bottom-nav? "d-none")
                             :data-bs-toggle :collapse
                             :data-bs-target "#primary-nav"
                             :aria-controls "primary-nav"
                             :aria-expanded false
                             :aria-label "Toggle Navigation"}
     [:span.navbar-toggler-icon]]
    (when (seq items)
      [:div#primary-nav.collapse.navbar-collapse
       [:ul.navbar-nav.me-auto.mb-2.mb-lg-0
        (->> (navbar-items items)
             (map (comp bs/nav-item with-badge-label))
             doall)]])
    [:div.d-flex.align-items-center
     (when (some #(= :search (:id %)) items)
       [:button.btn.btn-link.nav-link.p-0.ms-2
        {:type :button
         :class (when bottom-nav? "d-none d-lg-inline")
         :title "Click here, or press /, to search"
         :aria-label "Search"
         :on-click (fn [e]
                     (.preventDefault e)
                     (palette/open))}
        (icon :search)])
     (if authenticated?
       [:div.dropdown.ms-2
        [:button.btn.btn-link.p-0
         {:data-bs-toggle "dropdown"
          :aria-expanded false}
         (if profile-photo-url
           [:img.rounded-circle
            {:src profile-photo-url
             :style {:max-width "32px"}
             :alt "Profile Photo"}]
           (icon :person-circle))]
        [:ul.dropdown-menu.dropdown-menu-end
         [:li [:a.dropdown-item
               {:href "#"
                :on-click (fn [e]
                            (.preventDefault e)
                            (swap! state/theme #(if (= "dark" %) "light" "dark")))}
               (icon-with-text
                 (if (= "dark" @state/theme) :sun :moon)
                 "Theme"
                 :size :small)]]
         [:li [:a.dropdown-item
               {:href "/passkeys"}
               (icon-with-text :fingerprint "Passkeys"
                               :size :small)]]
         [:li [:a.dropdown-item
               {:href "#"
                :on-click (fn [e]
                            (.preventDefault e)
                            (logout))}
               (icon-with-text :box-arrow-left "Logout"
                               :size :small)]]]]
       [theme-toggle])]]])

(defmulti ^:private decorate-nav-item
  (fn [{:keys [id]} _opts]
    id))

(defmethod decorate-nav-item :default [item _opts] item)

(defmethod decorate-nav-item :scheduled
  [item {:keys [pending-scheduled-count]}]
  (cond-> item
    (pos? pending-scheduled-count)
    (assoc :badge pending-scheduled-count
           :badge-class "bg-info text-bg-info")))

(defmethod decorate-nav-item :review
  [item {:keys [pending-review-count]}]
  (cond-> item
    (pos? pending-review-count)
    (assoc :badge pending-review-count
           :badge-class "text-bg-warning"
           :tool-tip (str "Click here to review the "
                          pending-review-count
                          " transactions read from receipts and statements"))))

(defn- decorated-nav-items
  [active-nav]
  (make-reaction
    (fn []
      ; deref'd here, not in the (lazy) map, so the reaction tracks them
      (let [counts {:pending-scheduled-count @state/pending-scheduled-count
                    :pending-review-count @state/pending-review-count}]
        (map #(decorate-nav-item % counts)
             (nav-items @active-nav
                        @current-user
                        @current-entity))))))

(defn- nav
  [items bottom-nav?]
  (navbar
    items
    @current-entity
    {:profile-photo-url @state/profile-photo-url
     :authenticated? (boolean @current-user)
     :bottom-nav? bottom-nav?}))

(defn- alerts []
  (fn []
    (when (seq @notify/notifications)
      [:div#alerts.m-3
       (doall (for [n @notify/notifications]
                (bs/alert n)))])))

(defn- render-toasts []
  (when (seq @notify/toasts)
    (js/setTimeout bs/init-toasts 200)
    [:div.toast-container
     (->> @notify/toasts
          (map bs/toast)
          doall) ]))

(defn- entity-selection []
  (let [entities (r/cursor app-state [:entities])]
    (fn []
      [:div#entity-selection.offcanvas.offcanvas-top {:tab-index -1}
       [:div.offcanvas-header
        [:h5 "Entities"]
        [:button.btn-close.text-reset {:data-bs-dismiss :offcanvas
                                       :aria-label "Close" }]]
       [:div.offcanvas-body
        [:div.row
         [:div.col-md-3.offset-md-3
          [:div.list-group
           (let [current @current-entity]
             (->> @entities
                  (map (fn [entity]
                         ^{:key (str "entity-selection-" (:id entity))}
                         [:button.list-group-item.d-flex.align-items-center
                          {:on-click #(swap! app-state assoc :current-entity entity)
                           :data-bs-dismiss :offcanvas
                           :class (when (= (:id entity)
                                           (:id current))
                                    "active")}
                          (accent-swatch entity)
                          (:entity/name entity)]))))]]
         [:div.col-md-3
          [:ul.nav.nav-pills.nav-fill.flex-md-column
           [:li.nav-item
            [:a.nav-link {:href "/entities"
                          :data-bs-dismiss :offcanvas}
             "Manage Entities"]]]]]]])))

(defn- current-page []
  (let [page (r/cursor app-state [:page])
        active-nav (r/cursor app-state [:active-nav])
        items (decorated-nav-items active-nav)
        ; the bottom nav's slots are pages of the current entity
        bottom-nav? (make-reaction #(boolean (and @current-user
                                                  @current-entity)))]
    (fn []
      [:div.h-100 {:class (when @bottom-nav? "with-bottom-nav")}
       [nav @items @bottom-nav?]
       [entity-selection]
       [:div.container.h-100
        [alerts]
        [render-toasts]
        [@page]]
       (when @bottom-nav?
         [:<>
          [bottom-nav @items @active-nav]
          [command-palette @items]])])))

(defn mount-root []
  (let [mounted? (r/cursor app-state [:mounted?])]
    (when-not @mounted?
      (swap! app-state assoc :mounted? true :page #'dashboard/index)
      (rdc/render (rdc/create-root (.getElementById js/document "app"))
                  [current-page]))))

(defn- fetch-current-user []
  (+busy)
  (users/me :callback -busy
            :on-success #(swap! app-state assoc :current-user %)))

(defn- consume-profile-photo-cookie []
  (when-let [photo (cookies/get :profile-photo)]
    (swap! app-state assoc
           :profile-photo-url (js/decodeURIComponent photo))
    (cookies/remove! :profile-photo "/" nil)))

(defn- sign-in-from-cookie []
  (consume-profile-photo-cookie)
  (if @current-user
    (do
      (if (util/entity-ref? @current-user)
        (users/me :on-success #(reset! current-user %))
        (fetch-entities))
      (fetch-entities))
    (when-let [auth-token (cookies/get :auth-token)]
      (swap! app-state assoc :auth-token auth-token)
      (fetch-current-user)
      (fetch-entities))))

(def ^:private error-messages
  {"oauth_failed"
   "Sign in failed. Please try again."

   "github_email_required"
   (str "Unable to retrieve your GitHub email address. "
        "Please make an email address public in your GitHub profile settings, "
        "then revoke and re-authorize this app from GitHub Settings "
        "\u2192 Applications \u2192 Authorized OAuth Apps.")})

(defn- check-url-error []
  (let [params (js/URLSearchParams. js/window.location.search)
        error  (.get params "error")]
    (when error
      (notify/danger (get error-messages error "An unexpected error occurred."))
      (.replaceState js/window.history nil "" js/window.location.pathname))))

(defn- dispatch-or-not-found
  [path]
  (cond
    ; the routes match the path alone; dispatch! separates the query params
    (not (secretary/locate-route (first (string/split path #"[?#]"))))
    (swap! app-state assoc :page #'not-found)

    (or @current-user
        @auth-token
        (public-path? path))
    (secretary/dispatch! path)

    :else
    (do (return-path/remember! path)
        (accountant/navigate! "/login"))))

(defn- dispatch-or-return
  "Dispatches the current path, unless the user just signed in after being
  sent to sign in from another page, in which case it goes back there."
  []
  (if-let [path (when @auth-token (return-path/take!))]
    (accountant/navigate! path)
    (accountant/dispatch-current!)))

(defn init! []
  (when-let [endpoint (:otel-endpoint env)]
    (otel/init! endpoint))
  (accountant/configure-navigation!
   {:nav-handler dispatch-or-not-found
    :path-exists? (comp not server-path?)})
  (mount-root)
  (sign-in-from-cookie)
  (check-url-error)
  (dispatch-or-return)
  (when-not (:dev? env)
    (sw/register!)))

(init!)

(add-watch current-entity ::fetch-accounts watch-entity)
(add-watch current-entity ::load-pending-count app/watch-entity)
