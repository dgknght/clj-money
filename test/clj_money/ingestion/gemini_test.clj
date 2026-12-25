(ns clj-money.ingestion.gemini-test
  (:require [clojure.test :refer [deftest is]]
            [cheshire.core :as json]
            [clj-http.client :as http]
            [clj-money.otel :refer [with-tracing]]
            [clj-money.otel-helpers :refer [capture]]
            [clj-money.ingestion :as ing]
            [clj-money.ingestion.gemini :as gemini]))

(def ^:private jpeg
  (byte-array (map unchecked-byte [0xFF 0xD8 0xFF 0xE0 0x00])))

(deftest an-unsupported-image-type-cant-be-read
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Unsupported image type"
                        (gemini/request-body (.getBytes "GIF89a") "Read this" {} {}))))

(deftest the-request-includes-the-image-prompt-and-schema
  (let [body (gemini/request-body jpeg "Read this" {:type "object"} {})]
    (is (= [{:inlineData {:mimeType "image/jpeg"
                          :data "/9j/4AA="}}
            {:text "Read this"}]
           (get-in body [:contents 0 :parts])))
    (is (= {:text {:mimeType "APPLICATION_JSON"
                   :schema {:type "object"}}}
           (get-in body [:generationConfig :responseFormat])))
    (is (= 8192 (get-in body [:generationConfig :maxOutputTokens]))
        "Output tokens are limited by default")
    (is (= {:thinkingLevel "LOW"}
           (get-in body [:generationConfig :thinkingConfig]))
        "Thinking is kept low by default")))

(deftest the-request-includes-the-text-already-read
  (is (= [{:text "Subject: Your receipt"}
          {:text "Read this"}]
         (get-in (gemini/request-body {:text "Subject: Your receipt" :origin :email}
                                      "Read this"
                                      {}
                                      {})
                 [:contents 0 :parts]))))

(deftest the-thinking-level-can-be-set-or-omitted
  (is (= {:thinkingLevel "MINIMAL"}
         (get-in (gemini/request-body jpeg "Read this" {} {:thinking-level :minimal})
                 [:generationConfig :thinkingConfig])))
  (is (nil? (get-in (gemini/request-body jpeg "Read this" {} {:thinking-level nil})
                    [:generationConfig :thinkingConfig]))
      "It can be left out for models before Gemini 3"))

(def ^:private success-body
  {:candidates [{:content {:parts [{:text "{\"total\": 38.97, \"location_name\": \"Kroger\"}"}]}
                 :finishReason "STOP"}]
   :usageMetadata {:promptTokenCount 1800
                   :candidatesTokenCount 250
                   :thoughtsTokenCount 50}
   :modelVersion "gemini-3.6-flash"})

(deftest the-receipt-is-read-from-the-response
  (let [result (gemini/handle-success-response success-body)]
    (is (= {:total 38.97M
            :location-name "Kroger"}
           result))
    (is (decimal? (:total result))
        "Amounts are decimals")
    (is (= {:model "gemini-3.6-flash"
            :input-tokens 1800
            :output-tokens 300}
           (::ing/usage (meta result)))
        "Token usage is attached, counting thinking tokens as output")))

(deftest an-incomplete-response-is-an-error
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"ran out of output tokens"
                        (gemini/handle-success-response
                          {:candidates [{:content {:parts [{:text "{\"tot"}]}
                                         :finishReason "MAX_TOKENS"}]})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"did not return a receipt"
                        (gemini/handle-success-response
                          {:promptFeedback {:blockReason "SAFETY"}}))))

(deftest read-a-receipt
  (let [calls (atom [])
        reader (ing/receipt-reader {::ing/provider ::gemini/gemini
                                    :api-key "secret"
                                    :model "gemini-test"})]
    (with-redefs [http/post (fn [url req]
                              (swap! calls conj [url req])
                              {:status 200 :body success-body})]
      (is (= 38.97M
             (:total (ing/read-receipt reader
                                       jpeg
                                       {:id 1}
                                       {:account-options {:payment-accounts ["Discover"]}}))))
      (let [[url req] (first @calls)
            body (json/parse-string (:body req) true)]
        (is (= "https://generativelanguage.googleapis.com/v1beta/models/gemini-test:generateContent"
               url))
        (is (= "secret" (get-in req [:headers "x-goog-api-key"])))
        (is (false? (:throw-exceptions req))
            "An error status is returned rather than thrown, so the API's error message is logged")
        (is (= ["Discover"]
               (get-in body [:generationConfig :responseFormat :text :schema
                             :properties :payment_account :enum]))
            "The account options constrain the response")))))

(deftest a-failed-request-is-an-error
  (let [reader (ing/receipt-reader {::ing/provider ::gemini/gemini
                                    :api-key "secret"})]
    (with-redefs [http/post (constantly {:status 400
                                         :body {:error {:message "Bad key"}}})]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Error accessing the Gemini API. Bad key"
                            (ing/read-receipt reader jpeg {:id 1} {}))
          "The API's error message is included"))))

(defn- respond-in-turn
  "Returns a stub for http/post that returns the given statuses in turn,
  and an atom counting the calls"
  [& statuses]
  (let [calls (atom 0)]
    [(fn [_url _req]
       (let [status (nth statuses (min @calls (dec (count statuses))))]
         (swap! calls inc)
         (if (= 200 status)
           {:status 200 :body success-body}
           {:status status
            :body {:error {:message "High demand"}}})))
     calls]))

(deftest a-busy-model-is-retried
  (let [reader (ing/receipt-reader {::ing/provider ::gemini/gemini
                                    :api-key "secret"})
        [post calls] (respond-in-turn 503 429 200)
        pauses (atom [])]
    (with-redefs [http/post post
                  gemini/pause #(swap! pauses conj %)]
      (is (= 38.97M (:total (ing/read-receipt reader jpeg {:id 1} {}))))
      (is (= 3 @calls))
      (is (= [2000 4000] @pauses)
          "The delay doubles between attempts"))))

(deftest retries-are-limited
  (let [reader (ing/receipt-reader {::ing/provider ::gemini/gemini
                                    :api-key "secret"
                                    :max-attempts 2})
        [post calls] (respond-in-turn 503)]
    (with-redefs [http/post post
                  gemini/pause (constantly nil)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"High demand"
                            (ing/read-receipt reader jpeg {:id 1} {})))
      (is (= 2 @calls)))))

(deftest a-bad-request-is-not-retried
  (let [reader (ing/receipt-reader {::ing/provider ::gemini/gemini
                                    :api-key "secret"})
        [post calls] (respond-in-turn 400)]
    (with-redefs [http/post post
                  gemini/pause (constantly nil)]
      (is (thrown? clojure.lang.ExceptionInfo
                   (ing/read-receipt reader jpeg {:id 1} {})))
      (is (= 1 @calls)))))

(deftest an-api-key-is-required
  (is (thrown? AssertionError
               (ing/receipt-reader {::ing/provider ::gemini/gemini})))
  (is (thrown? AssertionError
               (ing/statement-reader {::ing/provider ::gemini/gemini}))))

(deftest read-a-statement
  (let [calls (atom [])
        reader (ing/statement-reader {::ing/provider ::gemini/gemini
                                      :api-key "secret"})
        pdf (.getBytes "%PDF-1.7")]
    (with-redefs [http/post (fn [url req]
                              (swap! calls conj [url req])
                              {:status 200
                               :body (assoc-in success-body
                                               [:candidates 0 :content :parts 0 :text]
                                               "{\"closing_balance\": 5936.31, \"account\": \"Checking\"}")})]
      (is (= {:closing-balance 5936.31M
              :account "Checking"}
             (ing/read-statement reader
                                 pdf
                                 {:id 1}
                                 {:account-options {:statement-accounts ["Checking"]}})))
      (let [[_ req] (first @calls)
            body (json/parse-string (:body req) true)]
        (is (= "application/pdf"
               (get-in body [:contents 0 :parts 0 :inlineData :mimeType])))
        (is (= ["Checking"]
               (get-in body [:generationConfig :responseFormat :text :schema
                             :properties :account :enum]))
            "The account options constrain the response")
        (is (< 8192 (get-in body [:generationConfig :maxOutputTokens]))
            "A statement is allowed more output than a receipt")))))

(deftest an-incomplete-statement-is-an-error
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"did not return a statement"
                        (gemini/handle-success-response
                          {:promptFeedback {:blockReason "SAFETY"}}
                          "statement"))))

(defn- traced-read
  "Reads the receipt within a span, as clj-money.otel.ingestion does, and
  returns the span's attributes"
  [post content & {:as config}]
  (let [reader (ing/receipt-reader (merge {::ing/provider ::gemini/gemini
                                           :api-key "secret"}
                                          config))
        {[span] :spans} (with-redefs [http/post post
                                      gemini/pause (constantly nil)]
                          (capture #(with-tracing [_ "ingestion/read-receipt"]
                                      (ing/read-receipt reader content {:id 1} {}))))]
    (:attributes span)))

(deftest a-read-is-traced-with-the-request-and-response
  (let [[post] (respond-in-turn 503 200)]
    (is (= {"gen_ai.request.model" "gemini-test"
            "clj_money.ingestion.timeout_ms" 240000
            "clj_money.ingestion.attempts" 2
            "http.response.status_code" 200
            "gen_ai.response.finish_reasons" ["STOP"]}
           (traced-read post
                        jpeg
                        :model "gemini-test"
                        :timeout-ms 240000)))))

(deftest the-default-model-and-timeout-are-traced
  (let [[post] (respond-in-turn 200)]
    (is (= {"gen_ai.request.model" "gemini-3.6-flash"
            "clj_money.ingestion.timeout_ms" 120000}
           (select-keys (traced-read post jpeg)
                        ["gen_ai.request.model"
                         "clj_money.ingestion.timeout_ms"])))))

(deftest an-error-response-is-traced
  (is (= {"http.response.status_code" 429
          "clj_money.ingestion.error.status" "RESOURCE_EXHAUSTED"
          "clj_money.ingestion.error.message" "Quota exceeded"}
         (select-keys (traced-read (constantly {:status 429
                                                :body {:error {:status "RESOURCE_EXHAUSTED"
                                                               :message "Quota exceeded"}}})
                                   jpeg
                                   :max-attempts 1)
                      ["http.response.status_code"
                       "clj_money.ingestion.error.status"
                       "clj_money.ingestion.error.message"]))))

(deftest an-incomplete-response-is-traced
  (is (= ["MAX_TOKENS"]
         ((traced-read (constantly {:status 200
                                    :body {:candidates [{:content {:parts [{:text "{\"tot"}]}
                                                         :finishReason "MAX_TOKENS"}]}})
                       jpeg)
          "gen_ai.response.finish_reasons"))))

(deftest categorize-transactions
  (let [calls (atom [])
        categorizer (ing/transaction-categorizer {::ing/provider ::gemini/gemini
                                                  :api-key "secret"})]
    (with-redefs [http/post (fn [url req]
                              (swap! calls conj [url req])
                              {:status 200
                               :body (assoc-in success-body
                                               [:candidates 0 :content :parts 0 :text]
                                               "{\"transactions\": [{\"index\": 0, \"category\": \"Groceries\"}]}")})]
      (is (= {:transactions [{:index 0 :category "Groceries"}]}
             (ing/categorize-transactions categorizer
                                          [{:index 0
                                            :transaction-date "2026-12-03"
                                            :description "KROGER #123"
                                            :amount -50M}]
                                          {:id 1}
                                          {:account-options {:category-accounts ["Groceries"]}})))
      (let [[_ req] (first @calls)
            body (json/parse-string (:body req) true)]
        (is (= "0. 2026-12-03 | KROGER #123 | -50"
               (get-in body [:contents 0 :parts 0 :text]))
            "The transactions are sent as text")
        (is (= ["Groceries"]
               (get-in body [:generationConfig :responseFormat :text :schema
                             :properties :transactions :items :properties :category :enum]))
            "The account options constrain the response")))))

(deftest an-api-key-is-required-to-categorize
  (is (thrown? AssertionError
               (ing/transaction-categorizer {::ing/provider ::gemini/gemini}))))
