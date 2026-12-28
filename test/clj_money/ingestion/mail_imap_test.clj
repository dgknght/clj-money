(ns clj-money.ingestion.mail-imap-test
  "Tests the IMAP mail client against an in-memory IMAP server"
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.string :as str]
            [clj-money.ingestion.mail :as mail])
  (:import java.util.Properties
           [jakarta.mail Flags Flags$Flag Session]
           [jakarta.mail.internet InternetAddress MimeMessage]
           com.icegreen.greenmail.server.AbstractServer
           com.icegreen.greenmail.store.MailFolder
           com.icegreen.greenmail.user.GreenMailUser
           [com.icegreen.greenmail.util GreenMail ServerSetup]))

(def ^:private password "secret")

(def ^:private ^:dynamic ^GreenMail *server* nil)
(def ^:private ^:dynamic ^GreenMailUser *user* nil)

(defn- with-server
  [f]
  (let [server (GreenMail. (.dynamicPort ServerSetup/IMAPS))]
    (.start server)
    (try
      (binding [*server* server
                *user* (.setUser server "receipts@example.com" "receipts" password)]
        (f))
      (finally
        (.stop server)))))

(defn- purge-messages
  [f]
  (.purgeEmailFromAllMailboxes *server*)
  (f))

(use-fixtures :once with-server)
(use-fixtures :each purge-messages)

(def ^:private client
  ; GreenMail's certificate is self-signed, and isn't issued to localhost
  (mail/imap-client {"mail.imaps.ssl.trust" "*"
                     "mail.imaps.ssl.checkserveridentity" "false"}))

(defn- mailbox []
  #:mailbox{:host "localhost"
            :port (.getPort (.getImaps *server*))
            :username "receipts"})

(defn- inbox ^MailFolder []
  (.getInbox (.getImapHostManager (.getManagers *server*)) *user*))

(defn- deliver-message
  "Delivers a message with the subject to the inbox, marked read if
  given :read, and returns its UID"
  [subject & {:keys [read]}]
  (.deliver *user*
            (doto (MimeMessage. (Session/getInstance (Properties.)))
              (.setFrom (InternetAddress. "store@example.com"))
              (.setRecipients jakarta.mail.Message$RecipientType/TO
                              "receipts@example.com")
              (.setSubject subject)
              (.setText "Thanks for shopping")))
  (let [uid (last (.getMessageUids (inbox)))]
    (when read
      (.setFlags (inbox) (Flags. Flags$Flag/SEEN) true uid nil false))
    uid))

(defn- uid-validity []
  (.getUidValidity (inbox)))

(defn- subject
  [{:keys [content]}]
  (some #(second (re-find #"^Subject: (.*)$" %))
        (str/split-lines (String. ^bytes content))))

(defn- fetch
  [state]
  (mail/fetch-messages client (mailbox) "INBOX" state password))

(defn- read?
  [uid]
  (.contains (.getFlags (.getMessage (inbox) uid)) Flags$Flag/SEEN))

(defn- open-connections
  "Returns the number of connections the IMAP server has open, waiting a
  moment for any that are closing"
  []
  (let [field (doto (.getDeclaredField AbstractServer "handlers")
                (.setAccessible true))
        connections #(count (.get field (.getImaps *server*)))]
    (loop [tries 20]
      (let [n (connections)]
        (if (and (pos? n) (pos? tries))
          (do (Thread/sleep 50)
              (recur (dec tries)))
          n)))))

(deftest fetch-the-unread-messages-on-the-first-check
  (let [read-uid (deliver-message "Receipt 1" :read true)
        unread-uid (deliver-message "Receipt 2")
        {:keys [messages] :as result} (fetch nil)]
    (is (= (uid-validity) (:uid-validity result))
        "The folder's UIDVALIDITY is returned")
    (is (= [unread-uid] (map :uid messages))
        "Only the unread messages are returned")
    (is (= ["Receipt 2"] (map subject messages))
        "The content of each message is returned")
    (is (not (read? unread-uid))
        "The messages aren't marked read")
    (is (read? read-uid))))

(deftest fetch-the-messages-after-the-last-uid-on-a-later-check
  (let [seen-uid (deliver-message "Receipt 1")
        read-uid (deliver-message "Receipt 2" :read true)
        unread-uid (deliver-message "Receipt 3")]
    (is (= [read-uid unread-uid]
           (map :uid (:messages (fetch {:last-uid seen-uid
                                        :uid-validity (uid-validity)}))))
        "The messages after the last UID are returned, read or not")
    (is (= [] (:messages (fetch {:last-uid unread-uid
                                 :uid-validity (uid-validity)})))
        "The last message isn't returned when nothing is new")))

(deftest fetch-the-unread-messages-when-uidvalidity-changes
  (let [seen-uid (deliver-message "Receipt 1")
        _ (deliver-message "Receipt 2" :read true)
        unread-uid (deliver-message "Receipt 3")]
    (is (= [seen-uid unread-uid]
           (map :uid (:messages (fetch {:last-uid seen-uid
                                        :uid-validity (inc (uid-validity))}))))
        "The unread messages are returned, ignoring the last UID")))

(deftest mark-messages-read
  (let [uid-1 (deliver-message "Receipt 1")
        uid-2 (deliver-message "Receipt 2")
        uid-3 (deliver-message "Receipt 3")]
    (mail/mark-read client (mailbox) "INBOX" password [uid-1 uid-3 (+ uid-3 100)])
    (is (read? uid-1) "A given message is marked read")
    (is (read? uid-3) "A given message is marked read")
    (is (not (read? uid-2)) "Another message isn't marked read")
    (testing "an empty list"
      (mail/mark-read client (mailbox) "INBOX" password [])
      (is (not (read? uid-2)) "No message is marked read"))))

(deftest close-the-connection
  (let [uid (deliver-message "Receipt 1")]
    (fetch nil)
    (mail/mark-read client (mailbox) "INBOX" password [uid]))
  (is (zero? (open-connections))
      "The connection is closed after each call")
  (is (thrown? ClassCastException
               ; a last UID that isn't a number fails while the folder is open
               (fetch {:last-uid "1" :uid-validity (uid-validity)})))
  (is (zero? (open-connections))
      "The connection is closed after a failure"))
