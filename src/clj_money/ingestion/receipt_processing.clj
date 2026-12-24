(ns clj-money.ingestion.receipt-processing
  "Reads a receipt that was uploaded or emailed, tracked by a
  receipt-ingestion, and creates the transaction for the user to review"
  (:require [clojure.tools.logging :as log]
            [clj-money.util :as util]
            [clj-money.images :as images]
            [clj-money.entities :as entities]
            [clj-money.entities.images :as img]
            [clj-money.ingestion :as ing]
            [clj-money.ingestion.receipts :as rcpts]
            [clj-money.ingestion.email :as email]
            [clj-money.mime :as mime]))

(defn- ->attachment
  [{:keys [mime-type filename content caption]} user trx]
  #:attachment{:transaction trx
               :image (util/->entity-ref
                        (img/find-or-create
                          #:image{:user user
                                  :original-filename (or filename "attachment")
                                  :content-type mime-type
                                  :content content}))
               :caption (or caption filename "Email attachment")})

(defn- extracted-attachments
  "Returns an attachment to the transaction for each image or PDF attached
  to the email uploaded as the receipt or, if there are none, for a PDF of
  the email's body, so that the receipt can be viewed without opening the
  email. Anything other than an email has none."
  [content user trx]
  (when (mime/message? content)
    (mapv #(->attachment % user trx)
          (or (seq (email/attachments content))
              (when-let [pdf (email/body-pdf content)]
                [{:mime-type "application/pdf"
                  :filename "email.pdf"
                  :caption "Email"
                  :content pdf}])))))

(defn- create-transaction
  [{:receipt-ingestion/keys [image] :as ingestion}
   receipt
   entity
   account-opts
   {:keys [content user]}]
  (let [trx (assoc (rcpts/make-trx receipt
                                   entity
                                   :account-options account-opts)
                   :id (util/temp-id))
        att #:attachment{:transaction trx
                         :image image
                         :caption "Receipt"}
        saved (last (entities/put-many
                      (concat [trx att]
                              (extracted-attachments content user trx)
                              [(assoc ingestion
                                      :receipt-ingestion/transaction (util/->entity-ref trx)
                                      :receipt-ingestion/receipt receipt)])))]
    (-> saved
        (assoc :receipt-ingestion/status :complete)
        entities/put)))

(defn- read-content
  [ingestion reader content user entity]
  (let [account-opts (rcpts/account-options entity)
        receipt (ing/read-receipt reader
                                  content
                                  entity
                                  {:account-options account-opts
                                   :ingestion-id (:id ingestion)})]
    ; an uploaded email may turn out not to be a receipt
    (if (false? (:is-receipt receipt))
      (entities/put (assoc ingestion
                           :receipt-ingestion/status :failed
                           :receipt-ingestion/failure-reason :not-a-receipt
                           :receipt-ingestion/error "That isn't a receipt."
                           :receipt-ingestion/receipt receipt))
      (create-transaction ingestion
                          receipt
                          entity
                          account-opts
                          {:content content
                           :user user}))))

(defn process
  "Reads the receipt of the ingestion (its image, or an email) with the
  reader and, if it is one, creates the transaction for the user to review.
  Returns the ingestion, complete or failed."
  [ingestion reader]
  (let [{:receipt-ingestion/keys [entity image] :as ingestion}
        (entities/put (assoc ingestion :receipt-ingestion/status :processing))
        entity (entities/find entity)]
    (try
      (let [{:image/keys [uuid user]} (entities/find image)]
        (if-let [content (images/get uuid)]
          (read-content ingestion reader content user entity)
          (do
            (log/errorf "[receipt-ingestion] content not found for image %s with uuid %s"
                        (:id image)
                        uuid)
            (entities/put (assoc ingestion
                                 :receipt-ingestion/status :failed
                                 :receipt-ingestion/failure-reason :image-missing
                                 :receipt-ingestion/error "The receipt image is no longer available.")))))
      (catch Exception e
        (log/errorf e "[receipt-ingestion] unable to read receipt %s" (:id ingestion))
        (entities/put (assoc ingestion
                             :receipt-ingestion/status :failed
                             :receipt-ingestion/error (ex-message e)))))))
