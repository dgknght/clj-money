(ns clj-money.ingestion.link
  "Downloads the receipt a link leads to, like one a store sends in a text
  message, so that it can be read as an uploaded file would be.

  The link comes from outside the app, so only public addresses are
  requested. Otherwise, a link could make the server send requests to, and
  return the responses of, other services on its own network."
  (:require [clojure.string :as str]
            [clojure.tools.logging :as log]
            [clj-http.client :as http]
            [clj-http.conn-mgr :as conn]
            [clj-http.cookies :as cookies]
            [clj-money.content-type :as ct]
            [clj-money.mime :as mime]
            [clj-money.pdf :as pdf])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream InputStream]
           [java.net Inet4Address InetAddress URI URISyntaxException]
           org.apache.http.conn.DnsResolver
           org.jsoup.Jsoup))

(def ^:private max-bytes (* 10 1024 1024))
(def ^:private connect-timeout-ms 10000)
(def ^:private socket-timeout-ms 15000)
(def ^:private download-timeout-ms 30000)

(defn- unreadable
  "An error with a message meant for the user"
  ([message] (unreadable message nil))
  ([message cause]
   (ex-info message {:type ::unreadable} cause)))

(defn unreadable?
  "Returns true if the exception is one thrown by download because of the
  link, rather than a fault of the app, in which case its message can be
  shown to the user"
  [e]
  (= ::unreadable (:type (ex-data e))))

(defn- ->block
  [cidr]
  (let [[address prefix] (str/split cidr #"/")]
    {:address (.getAddress (InetAddress/getByName address))
     :prefix (parse-long prefix)}))

(defn- in-block?
  [^InetAddress address {:keys [prefix] block :address}]
  (let [octets (.getAddress address)
        shift (- (* 8 (alength octets)) prefix)
        network #(.shiftRight (BigInteger. 1 ^bytes %) shift)]
    (and (= (alength octets) (alength ^bytes block))
         (= (network octets) (network block)))))

(def ^:private reserved-ipv4
  (mapv ->block ["0.0.0.0/8"
                 "10.0.0.0/8"
                 "100.64.0.0/10" ; shared by carriers, and by VPNs like Tailscale
                 "127.0.0.0/8"
                 "169.254.0.0/16"
                 "172.16.0.0/12"
                 "192.0.0.0/24"
                 "192.0.2.0/24"
                 "192.168.0.0/16"
                 "198.18.0.0/15"
                 "198.51.100.0/24"
                 "203.0.113.0/24"
                 "224.0.0.0/3"]))

(def ^:private global-ipv6 (->block "2000::/3"))

(def ^:private reserved-ipv6
  (mapv ->block ["2001::/23"       ; includes Teredo, which embeds an IPv4 address
                 "2001:db8::/32"
                 "2002::/16"]))    ; 6to4, which embeds an IPv4 address

(defn- public-address?
  [address]
  (if (instance? Inet4Address address)
    (not-any? #(in-block? address %) reserved-ipv4)
    (and (in-block? address global-ipv6)
         (not-any? #(in-block? address %) reserved-ipv6))))

; Checking the addresses as they're resolved for the connection, and not
; beforehand, covers each redirect, and a name that resolves differently the
; second time it's looked up
(def ^:private public-dns-resolver
  (reify DnsResolver
    (resolve [_ host]
      (let [addresses (InetAddress/getAllByName host)]
        (when-not (every? public-address? addresses)
          (log/warnf "[link] refused to request the non-public host %s" host)
          (throw (unreadable "That link doesn't lead to a public web site.")))
        addresses))))

(defn- validate-url
  [url]
  (let [uri (try
              (URI. (str url))
              (catch URISyntaxException e
                (throw (unreadable "That isn't a valid link." e))))]
    (when-not (and (#{"http" "https"} (some-> (.getScheme uri) str/lower-case))
                   (.getHost uri))
      (throw (unreadable "That isn't a valid link.")))
    (str uri)))

(defn- read-body
  "Reads the stream, giving up on one that's too large or too slow"
  [^InputStream in]
  (let [out (ByteArrayOutputStream.)
        buffer (byte-array 8192)
        deadline (+ (System/nanoTime) (* 1000000 download-timeout-ms))]
    (loop []
      (let [n (.read in buffer)]
        (when (pos? n)
          (.write out buffer 0 n)
          (when (< max-bytes (.size out))
            (throw (unreadable "The file at that link is too large.")))
          (when (neg? (- deadline (System/nanoTime)))
            (throw (unreadable "The site took too long to respond.")))
          (recur))))
    (.toByteArray out)))

(defn- request
  "Requests the URL, returning the :status, the :content-type (e.g.,
  \"text/html; charset=utf-8\") and the :content (bytes) of the response"
  [url]
  (let [manager (conn/make-regular-conn-manager {:dns-resolver public-dns-resolver})]
    (try
      (let [{:keys [status headers body]}
            (http/get url {:connection-manager manager
                           ; some sites set a cookie, then redirect
                           :cookie-store (cookies/cookie-store)
                           :cookie-policy :standard
                           :max-redirects 10
                           :connection-timeout connect-timeout-ms
                           :socket-timeout socket-timeout-ms
                           :headers {"User-Agent" "Mozilla/5.0 (compatible; clj-money)"
                                     "Accept" "text/html,application/pdf,image/*;q=0.9,*/*;q=0.5"}
                           :throw-exceptions false
                           :as :stream})]
        {:status status
         :content-type (get headers "content-type")
         :content (if body
                    (with-open [^InputStream in body]
                      (read-body in))
                    (byte-array 0))})
      (catch Exception e
        (if (unreadable? e)
          (throw e)
          (do
            (log/warn e "[link] unable to download the receipt")
            (throw (unreadable "Unable to reach the site at that link." e)))))
      (finally
        (conn/shutdown-manager manager)))))

(defn- charset
  [content-type]
  (when-let [[_ charset] (some->> content-type
                                  (re-find #"(?i)charset=\"?([^\s;\"]+)"))]
    (try
      (when (java.nio.charset.Charset/isSupported charset)
        charset)
      (catch IllegalArgumentException _ nil))))

(defn- simplify
  "Returns the page's HTML without its scripts or its styling. Its
  stylesheets aren't downloaded, and a layout with only some of its styles
  can push text off the page or hide it."
  [^bytes content content-type]
  (let [doc (Jsoup/parse (ByteArrayInputStream. content)
                         ^String (charset content-type)
                         "")]
    (.remove (.select doc "script, noscript, template, style, link, svg, iframe"))
    (doseq [attr ["style" "class" "width" "height"]]
      (.removeAttr (.select doc (str "[" attr "]")) attr))
    (.outerHtml doc)))

(defn- shows-amount?
  [text]
  (boolean (re-find #"\d[.,]\d{2}(?!\d)" text)))

(defn- page->pdf
  [content content-type]
  (let [html (simplify content content-type)]
    (when-not (shows-amount? (mime/html->text html))
      (throw (unreadable (str "No receipt was found at that link. It may have expired, or the "
                              "site may only show it in a browser. If you can open it, "
                              "take a screenshot and choose it with the File button."))))
    (pdf/render-html html)))

(defn- html?
  [content-type]
  (or (str/blank? content-type)
      (boolean (re-find #"(?i)^\s*(text/html|application/xhtml\+xml)" content-type))))

(def ^:private extensions
  {"application/pdf" "pdf"
   "image/jpeg" "jpg"
   "image/png" "png"
   "image/webp" "webp"})

(defn- ->file
  [mime-type content]
  {:content-type mime-type
   :filename (str "receipt." (extensions mime-type))
   :content content})

(defn download
  "Downloads the receipt at the URL, returning its :content (bytes),
  :content-type and :filename. A PDF or an image is returned as it is, and a
  web page as a PDF of its text.

  Throws an exception for which unreadable? is true if there's no receipt to
  be had from the link."
  [url]
  (let [{:keys [status content-type content]} (request (validate-url url))
        file-type (ct/sniff content)]
    (cond
      (not (<= 200 status 299))
      (throw (unreadable (format "The site at that link responded with an error (%s)."
                                 status)))

      file-type
      (->file file-type content)

      (html? content-type)
      (->file "application/pdf" (page->pdf content content-type))

      :else
      (throw (unreadable "That link doesn't lead to a web page, a PDF, or an image.")))))
