(ns clj-money.middleware
  (:require [clojure.tools.logging :as log]
            [clojure.pprint :refer [pprint]]
            [clojure.walk :refer [postwalk]]
            [clojure.string :as string]
            [ring.util.response :refer [response status]]
            [muuntaja.middleware :refer [wrap-format-negotiate
                                         wrap-format-request
                                         wrap-format-response]]
            [muuntaja.core :as muuntaja]
            [muuntaja.format.core :as fmt-core]
            [clj-money.core :refer [edn-readers]]
            [clj-money.dates :refer [serialize-local-date
                                     serialize-local-date-time]]
            [dgknght.app-lib.api :as api]
            [dgknght.app-lib.validation :as v]
            [dgknght.app-lib.inflection :refer [singular]]
            [clj-money.db :refer [unserialize-id]]
            [clj-money.formats :as fmts]
            [clj-money.authorization :as authorization]
            [clj-money.entities :as entities]
            [clj-money.api :refer [log-error]]
            [clj-money.honeybadger :as honeybadger]
            [clj-money.web.system :as system])
  (:import [java.io OutputStream Writer]
           java.math.BigDecimal
           com.fasterxml.jackson.core.JsonGenerator))

(defn- param-name
  [specified-name]
  (if (keyword? specified-name)
    (name specified-name)
    specified-name))

(defn- parse-id
  [v]
  (cond
    (string? v)
    (or (unserialize-id v)
        v)

    (coll? v)
    (mapv parse-id v)

    :else v))

(defn- ends-with-id?
  [s]
  (boolean (re-find #"id$" (param-name s))))

(def ^:private id-key?
  (every-pred (some-fn string?
                       keyword?)
              ends-with-id?))

(def ^:private id-param?
  (every-pred map-entry?
              (comp id-key? key)))

(defn- parse-id-params
  [params]
  (when params
    (postwalk (fn [x]
                (if (id-param? x)
                  (update-in x [1] parse-id)
                  x))
              params)))

(defn wrap-parse-id-params
  "Finds ID parameters and turns them into integers"
  [handler]
  (fn [request]
    (handler (update-in request [:params] parse-id-params))))

(defmulti handle-exception
  (fn [e _req]
    (when-let [data (ex-data e)]
      (if (::v/errors data)
        :validation
        (:type data)))))

(defmethod handle-exception ::authorization/forbidden
  [_ _]
  api/forbidden)

(defmethod handle-exception ::authorization/not-found
  [_ _]
  api/not-found)

(defmethod handle-exception ::authorization/no-rules
  [_ _]
  (-> {:message "no authorization rules"}
      response
      (status 500)))

(defmethod handle-exception ::entities/not-found
  [_ _]
  api/not-found)

(defmethod handle-exception :validation
  [e _]
  (let [msg (->> e
                 ex-data
                 (v/flat-error-messages)
                 (string/join "; "))]
    (api/response {:message msg}
                  400)))

(defmethod handle-exception :default
  [e req]
  (if-let [details (ex-data e)]
    (log/errorf e "Unexpected ExceptionInfo was encountered while handling the web request: %s" (pr-str details))
    (log/error e "Unexpected ExceptionInfo was encountered while handling the web request."))
  (honeybadger/notify e (-> req (system/component :services) :honeybadger))
  api/internal-server-error)

; TODO: Move this to the api namespace
(defn wrap-exceptions
  [handler]
  (fn [request]
    (try
     (handler request)
     (catch clojure.lang.ExceptionInfo e
       (log-error e "unexpected clojure error")
       (handle-exception e request))
     (catch Exception e
       (log-error e "unexpected error")
       (honeybadger/notify e (-> request (system/component :services) :honeybadger))
       (-> {:message (str "unexpected error: " (ex-message e))}
           response
           (status 500))))))

(defmulti ^:private conventionalize-content
  (fn [_content content-type] content-type))

(defmethod conventionalize-content :default
  [content _]
  content)

(defmethod conventionalize-content "application/json"
  [content _]
  (fmts/edn->json content))

(defmethod conventionalize-content "application/edn"
  [content _]
  (postwalk (fn [x]
              (if (entities/composite-id? x)
                (str x)
                x))
            content))

(defn- conventionalize-response
  [{:as res :keys [status]} content-type]
  (if (#{201 200} status)
    (update-in res [:body] #(conventionalize-content % content-type))
    res))

(defn- wrap-conventionalize-response
  [handler]
  (fn [{:as req :muuntaja/keys [response]}]
    (-> req
        handler
        (conventionalize-response (:format response)))))

(defn- wrap-infer-entity-type
  [handler]
  (fn [{:as req :reitit.core/keys [match]}]
    (let [final-segment (->> (string/split (:template match) #"/")
                             (remove #{"api"})
                             (remove #(re-find #"^:" %))
                             last)]
      (-> req
          (assoc :entity-type (singular final-segment))
          handler))))

(defmulti ^:private ->clj-keys (comp :format :muuntaja/request))

(defmethod ->clj-keys :default [req] req)

(defmethod ->clj-keys "application/json"
  [req]
  (update-in req
             [:body-params]
             fmts/json->edn))

(defn- wrap-clj-request-keys
  [handler]
  (fn [req]
    (-> req ->clj-keys handler)))

(def ^:private ^:dynamic *tag-decimals?* false)

; Captured once, so that reloading this namespace doesn't capture the
; method defined below and recurse
(defonce ^:private print-big-decimal
  (get-method print-method BigDecimal))

; Tag decimals only while encoding an EDN response, so that the client reads
; them as decimals rather than floating point numbers, while printing
; elsewhere (the REPL, logs) is unchanged
(defmethod print-method BigDecimal
  [^BigDecimal d ^Writer w]
  (if *tag-decimals?*
    (doto w
      (.write "#clj-money/decimal \"")
      (.write (.toPlainString d))
      (.write "\""))
    (print-big-decimal d w)))

(defn- edn-string
  [data]
  (binding [*tag-decimals?* true]
    (pr-str data)))

(defn- edn-encoder
  [_options]
  (reify
    fmt-core/EncodeToBytes
    (encode-to-bytes [_ data charset]
      (.getBytes ^String (edn-string data) ^String charset))
    fmt-core/EncodeToOutputStream
    (encode-to-output-stream [_ data charset]
      (let [s (edn-string data)]
        (fn [^OutputStream output-stream]
          (.write output-stream (.getBytes ^String s ^String charset)))))))

(def ^:private muuntoptions
  (-> muuntaja/default-options
      (assoc :default-format "application/edn")
      (assoc-in [:formats "application/edn" :encoder] [edn-encoder])
      ; muuntaja only reads #inst and #uuid unless given readers
      (assoc-in [:formats "application/edn" :decoder-opts] {:readers edn-readers})
      (assoc-in [:formats "application/json" :encoder-opts]
                {:encoders {clj_money.entities.CompositeID
                            (fn [x ^JsonGenerator gen]
                              (.writeString gen (str x)))
                            java.time.LocalDate
                            (fn [date ^JsonGenerator gen]
                              (.writeString gen (serialize-local-date date)))
                            java.time.LocalDateTime
                            (fn [date-time ^JsonGenerator gen]
                              (.writeString gen
                                            (serialize-local-date-time
                                              date-time)))}})))

(def ^:private muunstance
  (muuntaja/create muuntoptions))

(def wrap-format
  (comp #(wrap-format-negotiate % muunstance)
        #(wrap-format-request % muunstance)
        wrap-infer-entity-type
        wrap-clj-request-keys
        #(wrap-format-response % muunstance)
        wrap-conventionalize-response))
