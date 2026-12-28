(ns clj-money.api.test-helper
  (:require [clojure.java.io :as io]
            [clojure.pprint :refer [pprint]]
            [clojure.string :as string]
            [clojure.walk :refer [postwalk]]
            [ring.mock.request :as req]
            [ring.util.response :as res]
            [muuntaja.core :as muuntaja]
            [dgknght.app-lib.web :refer [format-decimal]]
            [clj-money.config :refer [env]]
            [clj-money.core :refer [edn-readers]]
            [clj-money.services :as services]
            [clj-money.web.auth :as auth])
  (:import [java.io File ByteArrayOutputStream]
           [com.fasterxml.jackson.core JsonGenerator]
           [org.apache.http.entity ContentType]
           [org.apache.http.entity.mime MultipartEntity]
           [org.apache.http.entity.mime.content StringBody FileBody]))

(defn add-auth
  [req user]
  (if user
    (req/header req "Authorization" (str "Bearer " (auth/make-token user (:auth-secret (services/config env)))))
    req))

(defmulti ^:private add-part
  (fn [_ _ value]
    (when (= File (type (:file value)))
      :file)))

(defmethod ^:private add-part :file
  [^MultipartEntity mpe k {:keys [content-type file]
                           :or {content-type "text/plain"}}]
  (.addPart mpe k (FileBody. ^File file
                             (ContentType/create content-type)
                             (.getName file))))

(defmethod ^:private add-part :default
  [^MultipartEntity mpe k v]
  (.addPart mpe k (StringBody. v)))

(defn- build-multipart-entity
  [params]
  (let [mpe (MultipartEntity.)]
    (doseq [[k v] params]
      (add-part mpe (name k) v))
    mpe))

(defn build-multipart-request
  [params]
  (let [^MultipartEntity mpe (build-multipart-entity params)
        content-length (.getContentLength mpe)
        content-type (.getValue (.getContentType mpe))]
    {:body (let [out (ByteArrayOutputStream.)]
             (.writeTo mpe out)
             (.close out)
             (io/input-stream (.toByteArray out)))
     :content-length content-length
     :content-type content-type
     :headers {"content-type" content-type
               "content-length" (str content-length)}}))

(defn no-content?
  [{:keys [status]}]
  (= 204 status))

(def expect-content?
  (complement no-content?))

(def muunstance
  (muuntaja/create
    (-> muuntaja/default-options
        (assoc-in [:formats "application/json" :encoder-opts]
                  {:encoders {clj_money.entities.CompositeID
                              (fn [x ^JsonGenerator gen]
                                (.writeString gen (str x)))}})
        (assoc-in [:formats "application/edn" :decoder-opts]
                  {:readers edn-readers}))))

(defn parse-body
  [{:keys [body] :as res}]
  (if (expect-content? res)
    (if-let [content-type (some-> res
                                  (res/get-header "content-type")
                                  (string/split #";")
                                  first)]
      (assoc res :parsed-body (try
                                (muuntaja/decode muunstance content-type body)
                                (catch Exception e
                                  {:error (ex-message e)
                                   :body body})))
      res)
    res))

(defn request
  [method path & {:keys [accept content-type body user]
                  :or {content-type "application/edn"}}]
  (let [accept (or accept content-type)]
    (cond-> (req/request method path)
      content-type (req/content-type content-type)
      accept (req/header :accept accept)
      body (assoc :body (muuntaja/encode muunstance content-type body))
      user (add-auth user))))

(defn ->json-entity-ref
  [{:keys [id]}]
  {:id (if (integer? id)
         id
         (str id))})

(defn jsonize-decimals
  "Formats the numbers in a JSON response body, other than ids, as decimal
  strings, so they can be compared with expectations regardless of scale.
  Decimals in an EDN response body are left as they are."
  [data]
  (postwalk (fn [x]
              (if (and (map-entry? x)
                       (not= :id (key x))
                       (number? (val x))
                       (not (decimal? (val x))))
                (update-in x [1] format-decimal)
                x))
            data))
