(ns clj-money.ingestion.gemini
  "Reads receipts and statements, and categorizes imported transactions,
  with the Google Gemini API"
  (:require [clojure.string :as str]
            [clojure.tools.logging :as log]
            [clojure.pprint :refer [pprint]]
            [camel-snake-kebab.core :refer [->kebab-case-keyword]]
            [cheshire.core :as json]
            [cheshire.parse :as json-parse]
            [clj-http.client :as http]
            [clj-money.base64 :as base64]
            [clj-money.content-type :as ct]
            [clj-money.io :refer [read-bytes]]
            [clj-money.otel :as otel]
            [clj-money.ingestion.receipts :as rcpts]
            [clj-money.ingestion.statements :as stmts]
            [clj-money.ingestion.transactions :as trxs]
            [clj-money.ingestion :as ing]))

(defn- content-type
  "Returns the MIME type of the image, judged by its leading bytes, as the
  API needs it and the image's stored content type isn't passed to the
  reader."
  [content]
  (or (ct/sniff content)
      (throw (ex-info "Unsupported image type" {}))))

(defn- content-part
  [content]
  (if (map? content)
    {:text (:text content)}
    {:inlineData {:mimeType (content-type content)
                  :data (base64/encode content)}}))

(defn request-body
  "Returns the body of a generateContent request asking the model to read
  the content: the image or PDF, as bytes, or, for content that's already
  been read (e.g., the text of an email, see clj-money.ingestion.email),
  {:text \"...\"}."
  [content prompt schema {:keys [max-output-tokens thinking-level]
                               :or {; thinking tokens count against this
                                    ; limit, so it leaves room for both
                                    max-output-tokens 8192
                                    ; reading a receipt needs little
                                    ; reasoning, and less is faster
                                    thinking-level "LOW"}}]
  {:contents [{:parts [(content-part content)
                       {:text prompt}]}]
   :generationConfig (cond-> {:temperature 0.2
                              :maxOutputTokens max-output-tokens
                              :responseFormat {:text {:mimeType "APPLICATION_JSON"
                                                      :schema schema}}}
                       ; models before Gemini 3 reject a thinking level
                       thinking-level (assoc :thinkingConfig
                                             {:thinkingLevel (str/upper-case
                                                               (name thinking-level))}))})

(def ^:private default-model "gemini-3.6-flash")

(def ^:private default-timeout-ms 120000) ; 2 minutes

(defn- url
  [{:keys [model]
    :or {model default-model}}]
  (format "https://generativelanguage.googleapis.com/v1beta/models/%s:generateContent"
          model))

(defn- post
  [req-body {:keys [api-key timeout-ms]
             :or {timeout-ms default-timeout-ms}
             :as opts}]
  (-> (http/post (url opts)
                 {:content-type "application/json"
                  :accept "application/json"
                  :headers {"x-goog-api-key" api-key}
                  :throw-exceptions false
                  :as :json
                  ; decode error responses too, for the API's error message
                  :coerce :always
                  :body (json/generate-string req-body)
                  :socket-timeout timeout-ms
                  :connection-timeout timeout-ms})
      (select-keys [:status :body])))

; The API answers 429 when the rate limit is reached, and 503 when the
; model is overloaded, both of which pass if the request is retried later
(def ^:private retryable? #{429 500 503})

(defn- pause
  [ms]
  (Thread/sleep (long ms)))

(defn- generate
  "Posts the request, retrying with exponential backoff if the API is
  temporarily unavailable."
  [req-body {:keys [max-attempts retry-delay-ms]
             :or {max-attempts 3
                  retry-delay-ms 2000}
             :as opts}]
  (loop [attempt 1
         delay-ms retry-delay-ms]
    (let [{:keys [status] :as response} (post req-body opts)
          span (otel/current-span)]
      (otel/set-attribute span :clj-money :ingestion :attempts (long attempt))
      (otel/set-attribute span "http" "response" "status_code" (long status))
      (if (and (retryable? status)
               (< attempt max-attempts))
        (do
          (log/warnf "The Gemini API responded %s, retrying in %sms" status delay-ms)
          (pause delay-ms)
          (recur (inc attempt) (* 2 delay-ms)))
        response))))

(defn handle-success-response
  "Returns the document (a receipt, by default) read from the response, with
  the token usage attached as metadata. Throws if the model didn't return
  one (e.g., the image was blocked, or the output was cut off)."
  ([body] (handle-success-response body "receipt"))
  ([{:keys [candidates promptFeedback usageMetadata modelVersion] :as body} document]
   (log/debugf "result: %s" (with-out-str (pprint body)))
   (let [{:keys [finishReason content]} (first candidates)
         text (some :text (:parts content))
         span (otel/current-span)]
     (when finishReason
       (otel/set-attribute span "gen_ai" "response" "finish_reasons" [finishReason]))
     (when-let [reason (:blockReason promptFeedback)]
       (otel/set-attribute span :clj-money :ingestion :block-reason reason))
     (when (= "MAX_TOKENS" finishReason)
       (throw (ex-info (format "The model ran out of output tokens before finishing the %s." document)
                       {:finish-reason finishReason
                        :usage usageMetadata})))
     (when-not (and text (= "STOP" finishReason))
       (throw (ex-info (format "The model did not return a %s." document)
                       {:finish-reason finishReason
                        :block-reason (:blockReason promptFeedback)})))
     ; amounts must be decimals, as doubles can't be rounded to cents
     (binding [json-parse/*use-bigdecimals?* true]
       (vary-meta (json/parse-string text ->kebab-case-keyword)
                  assoc
                  ::ing/usage
                  {:model modelVersion
                   :input-tokens (:promptTokenCount usageMetadata)
                   ; thinking tokens are billed as output
                   :output-tokens (some->> [(:candidatesTokenCount usageMetadata)
                                            (:thoughtsTokenCount usageMetadata)]
                                           (filter some?)
                                           seq
                                           (reduce +))})))))

(defn- handle-failure-response
  [status body]
  (log/errorf "Error accessing the Gemini API (%s): %s" status body)
  (let [{error-status :status :keys [message]} (:error body)
        span (otel/current-span)]
    (when error-status
      (otel/set-attribute span :clj-money :ingestion :error :status error-status))
    (when message
      (otel/set-attribute span :clj-money :ingestion :error :message message))
    (throw (ex-info (cond-> "Error accessing the Gemini API."
                      message (str " " message))
                    {:status status
                     :error-status error-status
                     :error message}))))

(defn- trace-request
  "Adds the model and timeout, defaults included, to the current span (see
  clj-money.otel.ingestion, which adds the content sent)"
  [{:keys [model timeout-ms]
    :or {model default-model
         timeout-ms default-timeout-ms}}]
  (let [span (otel/current-span)]
    (otel/set-attribute span "gen_ai" "request" "model" model)
    (otel/set-attribute span :clj-money :ingestion :timeout-ms (long timeout-ms))))

(defn- read-document
  [source document prompt schema opts]
  (let [content (if (map? source)
                  source
                  (read-bytes source))]
    (trace-request opts)
    (let [{:keys [status body]} (generate (request-body content
                                                        prompt
                                                        schema
                                                        opts)
                                          opts)]
      (if (<= 200 status 299)
        (handle-success-response body document)
        (handle-failure-response status body)))))

(defn- read-receipt*
  [source entity {:keys [account-options] :as opts}]
  {:pre [entity]}
  (read-document source
                 "receipt"
                 (rcpts/prompt entity)
                 (rcpts/schema account-options)
                 opts))

(defn- read-statement*
  [source entity {:keys [account-options] :as opts}]
  {:pre [entity]}
  (read-document source
                 "statement"
                 (stmts/prompt entity account-options)
                 (stmts/schema account-options)
                 ; a statement lists many more lines than a receipt does
                 (merge {:max-output-tokens 32768}
                        opts)))

(defn- categorize-transactions*
  [transactions entity {:keys [account-options] :as opts}]
  {:pre [entity]}
  (read-document (trxs/contents transactions)
                 "categorization"
                 (trxs/prompt entity)
                 (trxs/schema account-options)
                 opts))

(defmethod ing/receipt-reader ::gemini
  [{:keys [api-key] :as config}]
  {:pre [api-key]}
  (reify
    ing/ReceiptReader
    (read-receipt
      [_ source entity opts]
      (read-receipt* source
                     entity
                     (merge config opts)))
    ing/Closeable
    (close [_])))

; Gemini reads the PDF itself
(defmethod ing/statement-reader ::gemini
  [{:keys [api-key] :as config}]
  {:pre [api-key]}
  (reify
    ing/StatementReader
    (read-statement
      [_ source entity opts]
      (read-statement* source
                       entity
                       (merge config opts)))
    ing/Closeable
    (close [_])))

(defmethod ing/transaction-categorizer ::gemini
  [{:keys [api-key] :as config}]
  {:pre [api-key]}
  (reify
    ing/TransactionCategorizer
    (categorize-transactions
      [_ transactions entity opts]
      (categorize-transactions* transactions
                                entity
                                (merge config opts)))
    ing/Closeable
    (close [_])))
