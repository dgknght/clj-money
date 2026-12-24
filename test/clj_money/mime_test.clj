(ns clj-money.mime-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.java.io :as io]
            [clj-money.io :refer [read-bytes]]
            [clj-money.mime :as mime]))

(defn- email
  [filename]
  (read-bytes (io/file "fixtures/emails" filename)))

(deftest parse-the-headers-of-an-email
  (is (= {:subject "Your Kroger receipt"
          :message-id "<plain-1@kroger.example.com>"
          :from ["Kroger <receipts@kroger.example.com>"]
          :senders ["receipts@kroger.example.com"]}
         (select-keys (mime/parse (email "plain.eml"))
                      [:subject :message-id :from :senders]))))

(deftest parse-the-parts-of-an-email
  (let [{:keys [parts]} (mime/parse (email "attachment.eml"))]
    (is (= ["text/plain" "text/html" "application/pdf"]
           (map :mime-type parts)))
    (is (= "receipt.pdf" (:filename (last parts))))))

(deftest recognize-an-email
  (is (mime/message? (email "plain.eml")))
  (is (not (mime/message? (read-bytes (io/file "fixtures/attachment.jpg"))))))

(deftest parse-the-content-id-of-an-embedded-part
  (is (= [{:mime-type "text/html"}
          {:mime-type "image/png"
           :filename "logo.png"
           :embedded? true
           :content-id "logo@acme.example.com"}]
         (map #(dissoc % :content)
              (:parts (mime/parse (email "html_logo.eml")))))
      "The Content-ID is given without its angle brackets"))

(deftest show-the-images-of-an-email-in-place
  (let [{:keys [parts]} (mime/parse (email "html_logo.eml"))
        html (mime/inline-images (:content (first parts)) parts)]
    (is (re-find #"<img src=\"data:image/png;base64,iVBORw0KGgo[^\"]+\" alt=\"Acme\">" html)
        "An image from the email's own parts is given as a data URI")
    (is (not (re-find #"cid:" html))
        "An image the email doesn't have is left without a source")))

(deftest show-text-as-html
  (is (= "<html><body><pre>Milk    3.49\n&lt;Total&gt; 3.49</pre></body></html>"
         (mime/text->html "Milk    3.49\n<Total> 3.49"))
      "The text is escaped and keeps its layout"))
