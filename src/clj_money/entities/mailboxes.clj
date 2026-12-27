(ns clj-money.entities.mailboxes
  "A mailbox checked for emailed receipts (see clj-money.ingestion.mail).
  Each entity has at most one. The password is stored encrypted.

  The receipts are read from one or more folders. A label is read by naming
  its folder, since the main providers show labels as IMAP folders (e.g.
  Receipts in Gmail, Labels/Receipts in Proton Mail Bridge). UIDs only mean
  something within one folder, so :mailbox/folder-states keeps the poll
  state of each folder by its name: its :uid-validity and :last-uid."
  (:require [clojure.spec.alpha :as s]
            [dgknght.app-lib.core :refer [update-in-if
                                          present?]]
            [clj-money.entities :as entities]))

(s/def ::uid-validity (s/nilable int?))
(s/def ::last-uid (s/nilable int?))
(s/def ::folder-state (s/keys :opt-un [::uid-validity
                                       ::last-uid]))

(s/def :mailbox/entity ::entities/entity-ref)
(s/def :mailbox/host present?)
(s/def :mailbox/port (s/and int? pos?))
(s/def :mailbox/username present?)
(s/def :mailbox/password present?)
(s/def :mailbox/folders (s/coll-of present? :kind sequential? :min-count 1))
(s/def :mailbox/allowed-senders (s/nilable (s/coll-of string? :kind sequential?)))
(s/def :mailbox/folder-states (s/nilable (s/map-of string? ::folder-state)))
(s/def :mailbox/checked-at (s/nilable inst?))
(s/def :mailbox/error (s/nilable string?))

(s/def ::entities/mailbox (s/keys :req [:mailbox/entity
                                        :mailbox/host
                                        :mailbox/port
                                        :mailbox/username
                                        :mailbox/password
                                        :mailbox/folders]
                                  :opt [:mailbox/allowed-senders
                                        :mailbox/folder-states
                                        :mailbox/checked-at
                                        :mailbox/error]))

(defn- prune-folder-states
  "Forgets the poll state of a folder no longer checked"
  [{:mailbox/keys [folders] :as mailbox}]
  (update-in-if mailbox
                [:mailbox/folder-states]
                #(not-empty (select-keys % folders))))

; stored as edn, so the lists keep their shape in either storage
(defmethod entities/before-save :mailbox
  [mailbox]
  (-> mailbox
      prune-folder-states
      (update-in-if [:mailbox/folders] pr-str)
      (update-in-if [:mailbox/allowed-senders] pr-str)
      (update-in-if [:mailbox/folder-states] pr-str)))

(defn- upgrade
  "Reads a mailbox saved with a single folder, before :mailbox/folders,
  which Datomic still holds, as one with a list of one folder. Its poll
  state is forgotten, so its next check reads the folder's unread messages
  (a message already read isn't read again)."
  [{:mailbox/keys [folder folders] :as mailbox}]
  (cond-> (dissoc mailbox :mailbox/folder :mailbox/uid-validity :mailbox/last-uid)
    (and folder (nil? folders)) (assoc :mailbox/folders [folder])))

(defmethod entities/after-read :mailbox
  [mailbox _]
  (-> mailbox
      (update-in-if [:mailbox/folders] read-string)
      (update-in-if [:mailbox/allowed-senders] read-string)
      (update-in-if [:mailbox/folder-states] read-string)
      upgrade))
