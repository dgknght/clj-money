(ns clj-money.web.handler
  "Builds the Ring handler for the application as an Integrant component.

  The handler is built from the component values when the system is
  initialized, rather than when this namespace is loaded, so that
  configuration such as the session secret is only needed at runtime."
  (:require [clojure.tools.logging :as log]
            [clojure.pprint :refer [pprint]]
            [reitit.ring :as ring]
            [reitit.exception :refer [format-exception]]
            [reitit.middleware :as middleware]
            [ring.middleware.defaults :refer [wrap-defaults
                                              site-defaults
                                              api-defaults]]
            [ring.middleware.oauth2 :as oauth2]
            [ring.middleware.params :refer [wrap-params]]
            [ring.middleware.session :refer [wrap-session]]
            [ring.middleware.session.cookie :refer [cookie-store]]
            [integrant.core :as ig]
            [dgknght.app-lib.api :as api]
            [clj-money.otel.web :as otel]
            [clj-money.core]
            [clj-money.db :as db]
            [clj-money.images :as img]
            [clj-money.progress :as prog]
            [clj-money.web :as-alias web]
            [clj-money.web.system :as system]
            [clj-money.web.auth.google :as google-auth]
            [clj-money.web.auth.github :as github-auth]
            [clj-money.web.images :as images]
            [clj-money.middleware :refer [wrap-parse-id-params
                                          wrap-exceptions
                                          wrap-format]]
            [clj-money.entities :as entities]
            [clj-money.db.ref]
            [clj-money.db.sql.ref]
            [clj-money.db.datomic.ref]
            [clj-money.entities.ref]
            [clj-money.prices.ref]
            [clj-money.api.users :as users-api]
            [clj-money.api.imports :as imports-api]
            [clj-money.api.entities :as entities-api]
            [clj-money.api.commodities :as commodities-api]
            [clj-money.api.prices :as prices-api]
            [clj-money.api.accounts :as accounts-api]
            [clj-money.api.budgets :as budgets-api]
            [clj-money.api.budget-exports :as budget-exports-api]
            [clj-money.api.budget-items :as budget-items-api]
            [clj-money.api.reports :as reports-api]
            [clj-money.api.trading :as trading-api]
            [clj-money.api.transfers :as transfers-api]
            [clj-money.api.transactions :as transactions-api]
            [clj-money.api.transaction-items :as transaction-items-api]
            [clj-money.api.transaction-exports :as transaction-exports-api]
            [clj-money.api.scheduled-transactions :as sched-trans-api]
            [clj-money.api.attachments :as att-api]
            [clj-money.api.reconciliations :as recs-api]
            [clj-money.api.lots :as lots-api]
            [clj-money.api.lot-notes :as lot-notes-api]
            [clj-money.api.audit :as audit-api]
            [clj-money.api.invitations :as invitations-api]
            [clj-money.api.cli-logins :as cli-logins-api]
            [clj-money.api.passkeys :as passkeys-api]
            [clj-money.api.receipt-ingestions :as receipt-ingestions-api]
            [clj-money.api.images :as images-api]
            [clj-money.api.statement-ingestions :as statement-ingestions-api]
            [clj-money.api.mailboxes :as mailboxes-api]
            [clj-money.api.bank-imports :as bank-imports-api]
            [clj-money.web.users :refer [find-user-by-auth-token]]
            [clj-money.web.apps :as apps]))

(defn- wrap-request-logging
  [handler]
  (fn [{:keys [request-method uri query-string] :as req}]
    (if query-string
      (log/infof "Request %s \"%s?%s\"" request-method uri query-string)
      (log/infof "Request %s \"%s\"" request-method uri))
    (log/debugf "Request details %s \"%s\": %s"
                request-method
                uri
                (with-out-str
                  (pprint
                    (-> req
                        (dissoc :reitit.core/match
                                :reitit.core/router
                                ::system/system)
                        entities/scrub-sensitive-data))))
    (let [res (handler req)]
      (log/infof "Response %s \"%s\" -> %s" request-method uri (:status res))
      (log/debugf "Response details %s \"%s\": %s"
                  request-method
                  uri
                  (with-out-str
                    (pprint (entities/scrub-sensitive-data res))))
      res)))

(defn- wrap-merge-params
  [handler]
  (fn [{:keys [path-params body-params] :as req}]
    (handler (update-in req [:params] merge path-params body-params))))

(defn- session-store
  [env]
  (cookie-store {:key (.getBytes (or (:session-secret env)
                                     (throw (ex-info "SESSION_SECRET environment variable is required" {}))))}))

(defn- session-cookie-attrs
  "Returns the attributes for the session cookie. The cookie is marked Secure
  when the site is served over https, so that it is never sent over plain
  http. Local development is served over http, where a Secure cookie would
  not be sent back at all."
  [env]
  {:same-site :lax
   :http-only true
   :secure (= "https" (:site-protocol env))})

(defn- wrap-site []
  [wrap-defaults (dissoc site-defaults :session)])

(def ^:private oauth2-profile-fns
  {:google google-auth/oauth2-profile
   :github github-auth/oauth2-profile})

(defn- wrap-require-oauth2-state
  "Rejects an OAuth callback unless the session holds the state saved when
  the flow was launched. ring-oauth2 compares the session state to the
  callback's state with =, so a callback with neither would pass, letting an
  attacker sign a victim in to the attacker's account (login CSRF)."
  [handler profiles]
  (let [callback-uris (set (map :redirect-uri (vals profiles)))]
    (fn [{:keys [uri] :as req}]
      (if (and (callback-uris uri)
               (nil? (get-in req [:session ::oauth2/state])))
        (oauth2/state-mismatch-handler req)
        (handler req)))))

(defn- maybe-wrap-oauth2
  [handler {:keys [oauth]}]
  (if-let [profiles (->> oauth
                         (map (fn [[provider config]]
                                ((oauth2-profile-fns provider) config)))
                         (apply merge)
                         not-empty)]
    (-> handler
        (oauth2/wrap-oauth2 profiles)
        (wrap-require-oauth2-state profiles))
    handler))

(defn- wrap-components
  "Binds the component values that were supplied, so that requests use the
  storage, publisher, image storage and progress tracker factory of the
  running system. Components that are not supplied are left to their
  existing bindings."
  [handler {:keys [storage publisher image-storage tracker-factory]}]
  (fn [req]
    (binding [db/*storage* (or storage db/*storage*)
              entities/*publisher* (or publisher entities/*publisher*)
              img/*storage* (or image-storage img/*storage*)
              prog/*tracker-factory* (or tracker-factory prog/*tracker-factory*)]
      (handler req))))

(defn router []
  (ring/router ["/" {:middleware [otel/wrap-otel]}
                apps/routes
                ["auth/" {:middleware [:site
                                       wrap-merge-params
                                       wrap-request-logging]}
                 ["google/done" {:get {:handler google-auth/redirect-handler}}]
                 ["github/done" {:get {:handler github-auth/redirect-handler}}]]
                ["app/" {:middleware [:site
                                      wrap-merge-params
                                      wrap-parse-id-params
                                      :authentication
                                      wrap-request-logging]}
                 images/routes]
                ["oapi/" {:middleware [:api
                                       :wrap-format
                                       wrap-merge-params
                                       wrap-parse-id-params
                                       wrap-exceptions
                                       wrap-request-logging]}
                 users-api/unauthenticated-routes
                 invitations-api/unauthenticated-routes
                 passkeys-api/unauthenticated-routes]
                ; The CLI's client sends every request under api/, so these
                ; are kept there, without the authentication
                ["api/" {:middleware [:api
                                      :wrap-format
                                      wrap-merge-params
                                      wrap-exceptions
                                      wrap-request-logging]}
                 cli-logins-api/unauthenticated-routes]
                ["api/" {:middleware [:api
                                      :wrap-format
                                      wrap-merge-params
                                      wrap-parse-id-params
                                      :authentication
                                      wrap-exceptions
                                      wrap-request-logging]}
                 users-api/routes
                 entities-api/routes
                 commodities-api/routes
                 accounts-api/routes
                 transactions-api/routes
                 att-api/routes
                 budgets-api/routes
                 budget-exports-api/routes
                 budget-items-api/routes
                 imports-api/routes
                 prices-api/routes
                 lots-api/routes
                 lot-notes-api/routes
                 audit-api/routes
                 recs-api/routes
                 reports-api/routes
                 trading-api/routes
                 transfers-api/routes
                 transaction-items-api/routes
                 transaction-exports-api/routes
                 sched-trans-api/routes
                 invitations-api/routes
                 cli-logins-api/routes
                 passkeys-api/routes
                 receipt-ingestions-api/routes
                 statement-ingestions-api/routes
                 mailboxes-api/routes
                 bank-imports-api/routes
                 images-api/routes]]
               {:conflicts (fn [conflicts]
                             (log/warnf "The application has conflicting routes: %s"
                                        (format-exception :path-conflicts nil conflicts)))
                ::middleware/registry {:site (wrap-site)
                                       :api [wrap-defaults
                                             (-> api-defaults
                                                 (assoc-in [:params :multipart] true)
                                                 (assoc-in [:security :anti-forgery] false))]
                                       :wrap-format wrap-format
                                       :authentication [api/wrap-authentication
                                                        {:authenticate-fn find-user-by-auth-token}]}}))

(defn build
  "Returns the Ring handler for the application.

  Accepts a map with the application config (:env) and, optionally, the
  :storage, :image-storage and :tracker-factory components to bind for each
  request, and the :services component (the external service configuration
  from clj-money.services). All of the components are assoc'ed to each
  request (see clj-money.web.system). The OAuth middleware is configured from the
  :services component."
  [{:keys [env services] :as components}]
  (-> (ring/ring-handler
        (router)
        (ring/routes
          (apps/wrap-asset-caching
            (ring/create-resource-handler {:path "/"}))
          apps/spa-fallback
          (ring/create-default-handler)))
      (maybe-wrap-oauth2 services)
      (wrap-session {:store (session-store env)
                     :cookie-attrs (session-cookie-attrs env)})
      wrap-params
      (wrap-components components)
      (system/wrap-system components)))

(defmethod ig/init-key ::web/handler
  [_ components]
  (build components))
