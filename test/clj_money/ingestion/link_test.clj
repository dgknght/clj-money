(ns clj-money.ingestion.link-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [clj-http.core :as http]
            [dgknght.app-lib.web-mocks :refer [with-web-mocks]]
            [clj-money.pdf :as pdf]
            [clj-money.ingestion.link :as link])
  (:import [java.net ServerSocket SocketTimeoutException]))

(defn- respond
  "Returns mocks that respond to the receipt's link"
  [& {:keys [status content-type content]
      :or {status 200
           content-type "text/html; charset=utf-8"}}]
  {#"^https://receipts\.example\.com"
   (fn [_]
     {:status status
      :headers {"content-type" content-type}
      :body (io/input-stream (if (string? content)
                               (.getBytes ^String content "UTF-8")
                               content))})})

; Once any test has used with-web-mocks, its dispatcher stays in place of
; clj-http.core/request, and fails when given a request that isn't mocked.
; This is the function as it was before the tests started.
(def ^:private unmocked-request http/request)

(def ^:private url "https://receipts.example.com/abc")

(defn- download-error
  "Returns the message of the error meant for the user, if there is one"
  [url]
  (try
    (link/download url)
    nil
    (catch Exception e
      (if (link/unreadable? e)
        (ex-message e)
        (throw e)))))

(deftest download-a-web-page
  (with-web-mocks [_calls] (respond :content (str "<html><head><style>p { display: none }</style></head>"
                                                  "<body @click=\"go()\"><script>var total = 99.99;</script>"
                                                  "<noscript>Turn on JavaScript</noscript>"
                                                  "<p class=\"wide\" style=\"margin-left: 5000px\">Café Kroger"
                                                  "<table><tr><td>Total</td><td>$10.50</td></tr></table>"))
    (let [{:keys [content] :as result} (link/download url)
          {:keys [text]} (pdf/read-text content)]
      (is (= {:content-type "application/pdf"
              :filename "receipt.pdf"}
             (dissoc result :content)))
      (is (re-find #"Café Kroger" text))
      (is (re-find #"Total\s+\$10\.50" text))
      (is (not (re-find #"99\.99|JavaScript" text))
          "The scripts, and what's shown without them, are left out"))))

(deftest download-a-file
  (testing "a PDF served with the wrong content type"
    (let [content (pdf/render-html "<p>Total $10.50</p>")]
      (with-web-mocks [_calls] (respond :content-type "application/octet-stream"
                                        :content content)
        (let [result (link/download url)]
          (is (= {:content-type "application/pdf"
                  :filename "receipt.pdf"}
                 (dissoc result :content)))
          (is (= (seq content) (seq (:content result)))
              "The file is returned as it is")))))
  (testing "an image"
    (with-web-mocks [_calls] (respond :content-type "image/jpeg"
                                      :content (io/file "fixtures/attachment.jpg"))
      (is (= {:content-type "image/jpeg"
              :filename "receipt.jpg"}
             (dissoc (link/download url) :content))))))

(deftest refuse-a-page-without-a-receipt
  (with-web-mocks [_calls] (respond :content "<div id=\"app\"></div><script>render({total: 10.50})</script>")
    (is (re-find #"No receipt was found at that link.*screenshot"
                 (download-error url)))))

(deftest refuse-a-response-that-isnt-a-receipt
  (with-web-mocks [_calls] (respond :status 404 :content "Gone 10.50")
    (is (= "The site at that link responded with an error (404)."
           (download-error url))))
  (with-web-mocks [_calls] (respond :content-type "application/zip" :content "PK")
    (is (= "That link doesn't lead to a web page, a PDF, or an image."
           (download-error url))))
  (with-web-mocks [_calls] (respond :content (byte-array (inc (* 10 1024 1024))))
    (is (= "The file at that link is too large."
           (download-error url)))))

(deftest refuse-an-invalid-link
  (doseq [url [nil "" "not a link" "receipts.example.com/abc" "file:///etc/passwd" "https:///abc"]]
    (is (= "That isn't a valid link." (download-error url))
        (pr-str url))))

(deftest refuse-an-address-that-isnt-public
  (doseq [host ["127.0.0.1"
                "localhost"
                "2130706433" ; 127.0.0.1 as an integer
                "0.0.0.0"
                "10.0.0.1"
                "100.100.100.100"
                "169.254.169.254"
                "172.31.0.1"
                "192.168.1.1"
                "[::1]"
                "[::ffff:127.0.0.1]"
                "[fd00::1]"
                "[fe80::1]"
                "[64:ff9b::7f00:1]"
                "[2002:7f00:1::]"]]
    (with-redefs [http/request unmocked-request]
      (is (= "That link doesn't lead to a public web site."
             (download-error (str "http://" host "/receipt")))
          host))))

(deftest send-nothing-to-a-local-server
  (with-open [server (doto (ServerSocket. 0)
                       (.setSoTimeout 300))]
    (with-redefs [http/request unmocked-request]
      (download-error (str "http://127.0.0.1:" (.getLocalPort server) "/receipt")))
    (is (thrown? SocketTimeoutException (.accept server))
        "No connection is made")))
