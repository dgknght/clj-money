(ns clj-money.ingestion
  "Reads documents with a model. A provider can read receipts, statements,
  or both, and can categorize transactions imported from a bank download.
  Each kind of document is read by a system component of its own (see
  clj-money.ingestion.reader).

  A reader can decorate another, the one it's configured with under :reader,
  so that readers are composed in the config, e.g.:

    {:clj-money.ingestion/provider :clj-money.otel.ingestion/observable
     :reader {:clj-money.ingestion/provider :clj-money.ingestion.pdf/pdf
              :reader {:clj-money.ingestion/provider :clj-money.ingestion.ollama/ollama
                       :model \"qwen3:8b\"}}}")

(defprotocol ReceiptReader
  (read-receipt [_ source entity opts]
    "Read a receipt from photo, pdf, or email. opts may include the
    :ingestion-id of the record the receipt is read for, which is traced
    (see clj-money.otel.ingestion)."))

(defprotocol StatementReader
  (read-statement [_ source entity opts]
    "Read an account statement. The source is the PDF or, for a reader that
    can't open a PDF, the PDF's contents: {:text \"...\"} or, for a PDF
    with no text (e.g., one scanned from paper), the images of its pages,
    {:page-images [png-bytes ...]} or, base64-encoded for a reader that's
    sent them that way, {:images [base64 ...]}."))

(defprotocol TransactionCategorizer
  (categorize-transactions [_ transactions entity opts]
    "Suggest the account on the other side of each of the transactions
    imported from a bank download (see clj-money.bank-imports). Each
    transaction is a map of :index, :transaction-date, :description and
    :amount. opts has the :account-options (see
    clj-money.ingestion.transactions/account-options). Returns the model's
    answer, {:transactions [{:index 0 :category \"Household/Groceries\"}]}."))

(defprotocol Closeable
  (close [_] "Release resources held by the instance."))

(defn- provider
  "Returns the provider in the config or, for a reader that's already been
  created, ::reader"
  [config]
  (if (map? config)
    (::provider config)
    ::reader))

(defmulti receipt-reader
  "Returns a ReceiptReader (and Closeable) for the provider in the config.
  Given a reader in place of a config, returns the reader."
  provider)

(defmulti statement-reader
  "Returns a StatementReader (and Closeable) for the provider in the config.
  Given a reader in place of a config, returns the reader."
  provider)

(defmulti transaction-categorizer
  "Returns a TransactionCategorizer (and Closeable) for the provider in the
  config. Given a categorizer in place of a config, returns it."
  provider)

(defmethod receipt-reader ::reader
  [reader]
  reader)

(defmethod statement-reader ::reader
  [reader]
  reader)

(defmethod transaction-categorizer ::reader
  [categorizer]
  categorizer)

(defmethod receipt-reader :default
  [{::keys [provider]}]
  (throw (ex-info (format "The %s reader can't read receipts." provider)
                  {:provider provider})))

(defmethod statement-reader :default
  [{::keys [provider]}]
  (throw (ex-info (format "The %s reader can't read statements." provider)
                  {:provider provider})))

(defmethod transaction-categorizer :default
  [{::keys [provider]}]
  (throw (ex-info (format "The %s reader can't categorize transactions." provider)
                  {:provider provider})))
