(ns clj-money.ingestion.ollama
  (:require [clojure.tools.logging :as log]
            [clojure.pprint :refer [pprint]]
            [camel-snake-kebab.core :refer [->kebab-case-keyword]]
            [cheshire.core :as json]
            [cheshire.parse :as json-parse]
            [lambdaisland.uri :as uri]
            [clj-http.client :as http]
            [clj-money.ingestion.receipts :as rcpts]
            [clj-money.ingestion.statements :as stmts]
            [clj-money.ingestion.transactions :as trxs]
            [clj-money.ingestion :as ing]))

(defn- url
  [{:keys [host
           port
           scheme]
    :or {host "localhost"
         port 11434
         scheme "http"}}]
  (-> (uri/parse "/api/generate")
      (assoc :host host
             :port port
             :scheme scheme)
      uri/uri-str))

(defn request-body
  "Returns the body of a generate request asking the model to read the
  base64-encoded images. With no images, the prompt itself holds what is to
  be read."
  [images prompt schema {:keys [model
                                num-ctx
                                num-gpu
                                num-predict
                                seed
                                think]
                         :or {model "qwen2.5vl:7b"
                              num-ctx 8192
                              ; stops a model that's repeating itself, rather
                              ; than letting it run until the request times out
                              num-predict 1500}}]
  (cond-> {:model model
           :prompt prompt
           :stream false
           :format schema
           :options (cond-> {:temperature 0.2
                             :top_k 20
                             :top_p 0.8
                             :num_ctx num-ctx}
                      num-gpu (assoc :num_gpu num-gpu)
                      num-predict (assoc :num_predict num-predict)
                      seed (assoc :seed seed))}
    (seq images) (assoc :images (vec images))
    (some? think) (assoc :think think)))

(defn- nanos->seconds
  [nanos]
  (/ nanos 1e9))

(defn- usage
  "Returns the usage reported in the response body, in the form expected by
  clj-money.otel.ingestion. Ollama reports its timings in nanoseconds."
  [body req-body]
  {:model (:model body)
   :input-type (if (seq (:images req-body)) "image" "text")
   :input-tokens (:prompt_eval_count body)
   :output-tokens (:eval_count body)
   :durations (->> {:total (:total_duration body)
                    :load (:load_duration body)
                    :prompt-eval (:prompt_eval_duration body)
                    :eval (:eval_duration body)}
                   (keep (fn [[k v]]
                           (when v
                             [k (nanos->seconds v)])))
                   (into {}))})

(defn- handle-success-response
  [body req-body]
  (log/debugf "result: %s" (with-out-str (pprint (dissoc body :context))))
  (when (<= (get-in req-body [:options :num_ctx])
            (:prompt_eval_count body 0))
    (log/warnf "The prompt filled the context window (%s tokens) and may have been truncated"
               (:prompt_eval_count body)))
  ; amounts must be decimals, as doubles can't be rounded to cents
  (binding [json-parse/*use-bigdecimals?* true]
    (some-> body
            :response
            (json/parse-string ->kebab-case-keyword)
            (vary-meta assoc ::ing/usage (usage body req-body)))))

(defn- handle-failure-response
  [body source]
  (log/errorf "Error accessing the ollama service: %s" body)
  (throw (ex-info (if-let [error (:error body)]
                    (format "The ollama service returned an error: %s" error)
                    "Error accessing the ollama service.")
                  {:source source})))

(def ^:private default-options
  {:content-type "application/json"
   :accept "application/json"
   :throw-exceptions false
   :as :json
   ; ollama explains an error in a json body, e.g.,
   ; {"error": "model 'qwen3:8b' not found"}
   :coerce :always})

(defn- post-options
  [req-body {:keys [timeout-ms]
             :or {timeout-ms 300000}}] ; 5 minutes
  (merge default-options
         {:body (json/generate-string req-body)
          :socket-timeout timeout-ms
          :connection-timeout timeout-ms}))

(defn post-request
  "Posts the request body to the ollama generate endpoint and returns the
  status and the decoded body."
  [req-body opts]
  (log/debugf "request: %s"
              (with-out-str
                (pprint (update-in req-body [:images] count))))
  (http/post (url opts)
             (post-options req-body opts)))

(defn- send-request
  [req-body source opts]
  (let [{:keys [status body]} (post-request req-body opts)]
    (if (<= 200 status 299)
      (handle-success-response body req-body)
      (handle-failure-response body source))))

; A receipt read by OCR is sent as text to a text model, and one sent as an
; image to the vision model
(def ^:private receipt-defaults
  {:model "qwen3:8b"
   :vision-model "qwen2.5vl:7b"
   ; with thinking on, the reasoning uses up the output tokens
   :think false})

(def ^:private text-introductions
  {:email "The text of the email, which may hold a receipt, follows."})

(defn- receipt-request-body
  "Returns the body of a generate request asking the model to read the
  receipt, given its contents: {:text \"...\"}, the text read by OCR (see
  clj-money.ingestion.ocr) or, with :origin :email, the text of an email
  (see clj-money.ingestion.email), sent with the prompt to the text model,
  or {:images [base64 ...]} (see clj-money.ingestion.base64), sent to the
  vision model."
  [{:keys [text images origin]} entity {:keys [account-options vision-model] :as opts}]
  (let [prompt (rcpts/prompt entity)
        schema (rcpts/schema account-options)]
    (cond
      text
      (request-body []
                    (str prompt
                         "\n\n"
                         (text-introductions
                           origin
                           "The text of the receipt, read from the image by OCR, follows.")
                         "\n\n"
                         text)
                    schema
                    opts)

      images
      (request-body images
                    prompt
                    schema
                    (assoc opts :model vision-model))

      :else
      (throw (ex-info (str "The ollama models can't read a receipt, only its contents. "
                           "Configure the ollama reader under the :reader of a "
                           ":clj-money.ingestion.ocr/ocr or "
                           ":clj-money.ingestion.base64/base64 reader.")
                      {})))))

(defn- read-receipt*
  [contents entity opts]
  {:pre [entity]}
  (let [opts (merge receipt-defaults opts)]
    (send-request (receipt-request-body contents entity opts)
                  ; not the contents, which would put the receipt in the log
                  :receipt
                  opts)))

; A statement is much longer than a receipt, both the text read and the
; answer, and is better read as text than as images, which a text model
; handles better than a vision model of the same size
(def ^:private statement-defaults
  {:model "qwen3:8b"
   :vision-model "qwen2.5vl:7b"
   :num-ctx 32768
   :num-predict 8192
   ; with thinking on, the reasoning uses up the output tokens
   :think false})

(defn- statement-request-body
  "Returns the body of a generate request asking the model to read the
  statement, given the contents of its PDF, as the models can't open a PDF:
  {:text \"...\"} (see clj-money.ingestion.pdf), sent with the prompt to the
  text model, or, for a PDF without text (e.g., one scanned from paper),
  {:images [base64 ...]}, the images of its pages (see
  clj-money.ingestion.base64), sent to the vision model."
  [{:keys [text images]} entity {:keys [account-options vision-model] :as opts}]
  (let [prompt (stmts/prompt entity account-options)
        schema (stmts/schema account-options)]
    (cond
      text
      (request-body []
                    (str prompt
                         "\n\nThe text of the statement, extracted from the PDF, follows.\n\n"
                         text)
                    schema
                    opts)

      images
      (request-body images
                    prompt
                    schema
                    (assoc opts :model vision-model))

      :else
      (throw (ex-info (str "The ollama models can't read a PDF, only its contents. "
                           "Configure the ollama reader under the :reader of a "
                           ":clj-money.ingestion.pdf/pdf reader, and, for a PDF "
                           "without text, a :clj-money.ingestion.base64/base64 reader.")
                      {})))))

(defn- read-statement*
  [contents entity opts]
  {:pre [entity]}
  (let [opts (merge statement-defaults opts)]
    (send-request (statement-request-body contents entity opts)
                  ; not the contents, which would put the statement in the log
                  :statement
                  opts)))

; Categorizing a batch of transactions is a short text request, with a
; short answer for each transaction
(def ^:private transaction-defaults
  {:model "qwen3:8b"
   :num-ctx 16384
   :num-predict 4096
   ; with thinking on, the reasoning uses up the output tokens
   :think false})

(defn- categorize-transactions*
  [transactions entity {:keys [account-options] :as opts}]
  {:pre [entity]}
  (let [opts (merge transaction-defaults opts)]
    (send-request (request-body []
                                (str (:text (trxs/contents transactions))
                                     "\n\n"
                                     (trxs/prompt entity))
                                (trxs/schema account-options)
                                opts)
                  ; not the transactions, which would put them in the log
                  :transactions
                  opts)))

(defmethod ing/receipt-reader ::ollama
  [config]
  (reify
    ing/ReceiptReader
    (read-receipt
      [_ source entity opts]
      (read-receipt* source
                     entity
                     (merge config opts)))
    ing/Closeable
    (close [_])))

(defmethod ing/statement-reader ::ollama
  [config]
  (reify
    ing/StatementReader
    (read-statement
      [_ contents entity opts]
      (read-statement* contents
                       entity
                       (merge config opts)))
    ing/Closeable
    (close [_])))

(defmethod ing/transaction-categorizer ::ollama
  [config]
  (reify
    ing/TransactionCategorizer
    (categorize-transactions
      [_ transactions entity opts]
      (categorize-transactions* transactions
                                entity
                                (merge config opts)))
    ing/Closeable
    (close [_])))
