(ns clj-money.ingestion.mail-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [clojure.java.io :as io]
            [integrant.core :as ig]
            [dgknght.app-lib.test-assertions]
            [clj-money.entities.ref]
            [clj-money.images.sql]
            [clj-money.db.ref]
            [clj-money.util :as util]
            [clj-money.io :refer [read-bytes]]
            [clj-money.crypto :as crypto]
            [clj-money.entities :as entities]
            [clj-money.ingestion :as ing]
            [clj-money.ingestion.mail :as mail]
            [clj-money.test-helpers :refer [reset-db]]
            [clj-money.test-context :refer [with-context
                                            basic-context
                                            find-entity
                                            find-accounts
                                            find-mailbox]]))

(use-fixtures :each reset-db)

(def ^:private test-key "MDEyMzQ1Njc4OWFiY2RlZjAxMjM0NTY3ODlhYmNkZWY=")

(def ^:private receipt
  {:date "2026-11-02"
   :location-name "Kroger"
   :total 6.48M
   :tax 0M
   :tax-rate 0M
   :payment-account "Checking"
   :line-items [{:description "Groceries"
                 :amount 6.48M
                 :account "Groceries"}]})

(def ^:private reader
  (reify
    ing/ReceiptReader
    (read-receipt [_ _source _entity _opts] receipt)
    ing/Closeable
    (close [_])))

(defn- email
  [filename]
  (read-bytes (io/file "fixtures/emails" filename)))

(defn- client
  "Returns a mail client that returns the messages, in the Receipts folder
  unless given a map of folder names to messages, and that records the UIDs
  it marks read in the marked atom (by folder, when given a map), the
  passwords it's given in the passwords atom, and the folders and states
  it's asked to fetch in the fetched atom. A folder whose messages are an
  exception fails."
  [{:keys [messages uid-validity marked passwords fetched]
    :or {uid-validity 99}}]
  (let [by-folder? (map? messages)
        messages (if by-folder? messages {"Receipts" messages})]
    (reify mail/MailClient
      (fetch-messages [_ _mailbox folder state password]
        (when passwords (swap! passwords conj password))
        (when fetched (swap! fetched conj [folder state]))
        (let [msgs (get-in messages [folder])]
          (when (instance? Exception msgs)
            (throw msgs))
          {:uid-validity uid-validity
           :messages msgs}))
      (mark-read [_ _mailbox folder _password uids]
        (if by-folder?
          (swap! marked update-in [folder] (fnil into []) uids)
          (swap! marked into uids))))))

(def ^:private failing-client
  (reify mail/MailClient
    (fetch-messages [_ _mailbox _folder _state _password]
      (throw (ex-info "Authentication failed" {})))
    (mark-read [_ _mailbox _folder _password _uids])))

(def ^:private mailbox-context
  (conj basic-context
        #:mailbox{:entity "Personal"
                  :host "imap.example.com"
                  :port 993
                  :username "receipts@example.com"
                  :password (crypto/encrypt "secret" test-key)
                  :folders ["Receipts"]
                  :allowed-senders ["@kroger.example.com"]}))

(defn- configure-ingestion! []
  (let [entity (find-entity "Personal")
        [checking groceries] (find-accounts "Checking" "Groceries")]
    (entities/put (-> entity
                      (assoc-in [:entity/settings :settings/expense-accounts]
                                #{(util/->entity-ref groceries)})
                      (assoc-in [:entity/settings :settings/payment-methods]
                                #{(util/->entity-ref checking)})))))

(defn- ingestions []
  (entities/select #:receipt-ingestion{:entity (find-entity "Personal")}))

(deftest read-the-receipts-in-a-mailbox
  (with-context mailbox-context
    (configure-ingestion!)
    (let [marked (atom [])
          passwords (atom [])
          checked (mail/check-mailbox
                    (find-mailbox "Personal")
                    {:client (client {:messages [{:uid 5 :content (email "plain.eml")}
                                                 {:uid 6 :content (email "attachment.eml")}]
                                      :marked marked
                                      :passwords passwords})
                     :reader reader
                     :key test-key})
          [ingestion :as all] (ingestions)]
      (is (= ["secret"] @passwords)
          "The client is given the decrypted password")
      (is (= 1 (count all))
          "The message from a sender that isn't allowed isn't read")
      (is (comparable? #:receipt-ingestion{:status :complete
                                           :message-id "<plain-1@kroger.example.com>"}
                       ingestion)
          "The receipt is read and the message is recorded")
      (is (= :pending (:transaction/review-status
                        (entities/find (:receipt-ingestion/transaction ingestion))))
          "The transaction awaits review")
      (is (= "message/rfc822"
             (:image/content-type (entities/find (:receipt-ingestion/image ingestion))))
          "The email is saved")
      (is (= [5] @marked)
          "The message that was read is marked read, and the other is left alone")
      (is (= {"Receipts" {:uid-validity 99
                          :last-uid 6}}
             (:mailbox/folder-states (entities/find checked)))
          "The last message seen is recorded")
      (is (nil? (:mailbox/error (entities/find checked)))
          "No error is recorded")
      (is (:mailbox/checked-at (entities/find checked))
          "The time of the check is recorded"))))

(deftest a-message-is-read-only-once
  (with-context mailbox-context
    (configure-ingestion!)
    (let [marked (atom [])
          opts {:client (client {:messages [{:uid 5 :content (email "plain.eml")}]
                                 :marked marked})
                :reader reader
                :key test-key}]
      (mail/check-mailbox (find-mailbox "Personal") opts)
      ; e.g., after the folder's UIDVALIDITY changed
      (mail/check-mailbox (find-mailbox "Personal") opts)
      (is (= 1 (count (ingestions)))
          "The message is read once")
      (is (= [5 5] @marked)
          "The message is marked read again"))))

(def ^:private two-folder-context
  (conj basic-context
        #:mailbox{:entity "Personal"
                  :host "imap.example.com"
                  :port 993
                  :username "receipts@example.com"
                  :password (crypto/encrypt "secret" test-key)
                  :folders ["Receipts" "Labels/Receipts"]
                  :folder-states {"Receipts" {:uid-validity 99
                                              :last-uid 4}}}))

(deftest read-the-receipts-in-each-folder
  (with-context two-folder-context
    (configure-ingestion!)
    (let [marked (atom {})
          fetched (atom [])
          checked (mail/check-mailbox
                    (find-mailbox "Personal")
                    {:client (client {:messages {"Receipts" [{:uid 5 :content (email "plain.eml")}]
                                                 "Labels/Receipts" [{:uid 12 :content (email "plain.eml")}
                                                                    {:uid 13 :content (email "html.eml")}]}
                                      :marked marked
                                      :fetched fetched})
                     :reader reader
                     :key test-key})]
      (is (= [["Receipts" {:uid-validity 99 :last-uid 4}]
              ["Labels/Receipts" nil]]
             @fetched)
          "Each folder is checked from where its last check left off")
      (is (= 2 (count (ingestions)))
          "The receipts are read, and a message in both folders is read once")
      (is (= {"Receipts" [5]
              "Labels/Receipts" [12 13]}
             @marked)
          "The messages are marked read in their folders")
      (is (= {"Receipts" {:uid-validity 99 :last-uid 5}
              "Labels/Receipts" {:uid-validity 99 :last-uid 13}}
             (:mailbox/folder-states (entities/find checked)))
          "The last message seen in each folder is recorded"))))

(deftest a-new-uid-validity-starts-the-folder-over
  (with-context two-folder-context
    (let [checked (mail/check-mailbox
                    (find-mailbox "Personal")
                    {:client (client {:messages {"Receipts" [{:uid 2 :content (email "plain.eml")}]
                                                 "Labels/Receipts" []}
                                      :uid-validity 100
                                      :marked (atom {})})
                     :reader reader
                     :key test-key})]
      (is (= {:uid-validity 100 :last-uid 2}
             (get-in (entities/find checked) [:mailbox/folder-states "Receipts"]))))))

(deftest a-folder-that-cant-be-checked-doesnt-stop-the-others
  (with-context two-folder-context
    (configure-ingestion!)
    (let [checked (mail/check-mailbox
                    (find-mailbox "Personal")
                    {:client (client {:messages {"Receipts" (ex-info "Folder not found" {})
                                                 "Labels/Receipts" [{:uid 12 :content (email "plain.eml")}]}
                                      :marked (atom {})})
                     :reader reader
                     :key test-key})
          retrieved (entities/find checked)]
      (is (= 1 (count (ingestions)))
          "The receipt in the other folder is read")
      (is (= "Receipts: Folder not found" (:mailbox/error retrieved))
          "The error is recorded, with its folder")
      (is (= {"Receipts" {:uid-validity 99 :last-uid 4}
              "Labels/Receipts" {:uid-validity 99 :last-uid 12}}
             (:mailbox/folder-states retrieved))
          "The folder that failed keeps its state"))))

(deftest a-failed-check-is-recorded
  (with-context mailbox-context
    (let [checked (mail/check-mailbox (find-mailbox "Personal")
                                      {:client failing-client
                                       :reader reader
                                       :key test-key})]
      (is (comparable? #:mailbox{:error "Authentication failed"}
                       (entities/find checked))
          "The error is recorded")
      (is (nil? (:mailbox/folder-states (entities/find checked)))
          "No message is recorded as seen"))))

(deftest a-password-that-cant-be-decrypted-is-reported
  (with-context mailbox-context
    (let [checked (mail/check-mailbox (find-mailbox "Personal")
                                      {:client (client {:messages []
                                                        :marked (atom [])})
                                       :reader reader
                                       :key "ZmVkY2JhOTg3NjU0MzIxMGZlZGNiYTk4NzY1NDMyMTA="})]
      (is (:mailbox/error (entities/find checked))
          "The error is recorded"))))

(deftest check-every-mailbox
  (with-context mailbox-context
    (configure-ingestion!)
    (mail/check-mailboxes {:client (client {:messages [{:uid 5 :content (email "plain.eml")}]
                                            :marked (atom [])})
                           :reader reader
                           :key test-key})
    (is (= 1 (count (ingestions)))
        "The receipt in the mailbox is read")))

(deftest the-poller-is-off-unless-enabled
  (is (nil? (ig/init-key ::ing/mail-poller {}))))

(deftest the-poller-checks-the-mailboxes-on-an-interval
  (let [executor (ig/init-key ::ing/mail-poller {:enabled? true
                                                 :interval-minutes 60})]
    (is (instance? java.util.concurrent.ScheduledExecutorService executor)
        "The checks are scheduled")
    (ig/halt-key! ::ing/mail-poller executor)
    (is (.isShutdown ^java.util.concurrent.ExecutorService executor)
        "The checks stop when the system is halted")))
