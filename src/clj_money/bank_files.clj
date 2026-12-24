(ns clj-money.bank-files
  "Reads the transactions in a file downloaded from a bank: OFX, which also
  covers QFX and QBO (OFX with Intuit's headers), or CSV (issue #482).

  Each transaction is read as a map:

    :transaction-date - the date to post it on (a LocalDate)
    :amount           - a decimal, positive when money came into the
                        account and negative when it went out, for a bank
                        account and a credit card alike
    :description      - the payee or description, as the bank gives it
    :fit-id           - the bank's ID for the transaction (OFX FITID); OFX
                        only

  The format is read from the content, not the file's name, because banks
  sometimes send a different format than the one asked for."
  (:require [clojure.data.csv :as csv]
            [clojure.string :as string])
  (:import [java.time DateTimeException LocalDate]))

(defn- invalid
  [msg data]
  (ex-info msg (assoc data ::error ::invalid)))

(defn format-of
  "Returns the format of a bank file's contents: :ofx or :csv. Throws for a
  QIF file, which isn't supported."
  [text]
  (cond
    (re-find #"(?i)OFXHEADER|<OFX>" text) :ofx
    (re-find #"(?i)\A\s*!Type:" text) (throw (invalid "QIF files are not supported. Download the transactions as OFX, QFX, QBO or CSV."
                                                      {:format :qif}))
    :else :csv))

(defmulti ^:private parse*
  (fn [format _text _opts] format))

(defn parse
  "Returns the transactions in a bank file's contents (a string), in the
  order the file lists them. Transactions with no amount are included.

  Options:
    :format     - :ofx or :csv, to skip reading the format from the content
    :date-basis - :transaction (default) to post on the date of the
                  transaction, or :posted to post on the date the bank
                  posted it. When the file has only one of them, it's used
    :invert?    - true to reverse the sign of each amount, for a file that
                  lists money out of the account as positive
    :columns    - CSV only: the names of the columns that hold each field,
                  for the ones that aren't found by their usual names. Keys
                  are :transaction-date, :posted-date, :description,
                  :amount, :debit and :credit. A file has either an amount
                  column, or a debit and a credit column, in which a debit
                  is money out of the account and a credit money into it

  Throws an ex-info with ::error ::invalid when the file can't be read."
  [text & {:as opts}]
  (let [text (string/replace text #"\A\uFEFF" "")
        format (or (:format opts) (format-of text))]
    (cond->> (parse* format text opts)
      (:invert? opts) (mapv #(update-in % [:amount] -)))))

(defn- parse-amount
  "Parses an amount like -1,234.56, $12.00 or (12.00), which is negative"
  [value]
  (let [trimmed (string/trim (or value ""))
        negative? (re-matches #"\(.*\)" trimmed)
        digits (string/replace trimmed #"[$,()\s]" "")]
    (if (re-matches #"[+-]?(\d+\.?\d*|\.\d+)" digits)
      (cond-> (bigdec (string/replace digits #"^\+" ""))
        negative? -)
      (throw (invalid (str "Invalid amount: " value) {:value value})))))

(defn- local-date
  [y m d value]
  (try
    (LocalDate/of (parse-long y) (parse-long m) (parse-long d))
    (catch DateTimeException _
      (throw (invalid (str "Invalid date: " value) {:value value})))))

(defn- choose-date
  [{:keys [transaction-date posted-date]} {:keys [date-basis]}]
  (if (= :posted date-basis)
    (or posted-date transaction-date)
    (or transaction-date posted-date)))

; OFX

(def ^:private character-entities
  {"amp" "&" "lt" "<" "gt" ">" "quot" "\"" "apos" "'" "nbsp" " "})

(defn- decode-entities
  [text]
  (string/replace text
                  #"&(#\d+|[a-zA-Z]+);"
                  (fn [[match entity]]
                    (if (string/starts-with? entity "#")
                      (String. (Character/toChars (parse-long (subs entity 1))))
                      (get character-entities (string/lower-case entity) match)))))

(defn- ofx-value
  "Returns the value of an element in a block of OFX. OFX 1.x is SGML, in
  which a value runs to the next tag or line break and has no closing tag;
  OFX 2.x is XML. Reading up to the next < or line break handles both."
  [block tag]
  (some-> (re-find (re-pattern (str "(?i)<" tag ">([^<\\r\\n]*)")) block)
          second
          string/trim
          not-empty
          decode-entities))

(defn- ofx-date
  "Parses an OFX date, YYYYMMDD optionally followed by a time and zone"
  [value]
  (when value
    (if-let [[_ y m d] (re-find #"^(\d{4})(\d{2})(\d{2})" value)]
      (local-date y m d value)
      (throw (invalid (str "Invalid OFX date: " value) {:value value})))))

(defn- ofx-transactions
  [text]
  (re-seq #"(?is)<STMTTRN>.*?(?=</STMTTRN>|<STMTTRN>|</BANKTRANLIST>|\z)" text))

(defmethod parse* :ofx
  [_ text opts]
  (mapv (fn [block]
          (let [posted (or (ofx-date (ofx-value block "DTPOSTED"))
                           (throw (invalid "An OFX transaction has no DTPOSTED"
                                           {:fit-id (ofx-value block "FITID")})))]
            (cond-> {:transaction-date (choose-date
                                         {:transaction-date (ofx-date (ofx-value block "DTUSER"))
                                          :posted-date posted}
                                         opts)
                     :amount (parse-amount (ofx-value block "TRNAMT"))
                     :description (or (ofx-value block "NAME")
                                      (ofx-value block "MEMO")
                                      "")}
              (ofx-value block "FITID") (assoc :fit-id (ofx-value block "FITID")))))
        (ofx-transactions text)))

; CSV

(def ^:private column-names
  "The usual names of the columns that hold each field, in order of
  preference, lower case"
  {:transaction-date ["transaction date" "trans. date" "trans date" "date"]
   :posted-date ["posted date" "post date" "posting date"]
   :description ["description" "payee" "name" "merchant"]
   :amount ["amount"]
   :debit ["debit" "withdrawal" "withdrawals"]
   :credit ["credit" "deposit" "deposits"]})

(defn- normalize-name
  [name]
  (string/lower-case (string/trim name)))

(defn- column-indexes
  "Returns the index of the column for each field, from the columns given
  in the options, or else found by their usual names"
  [header columns]
  (let [indexes (into {}
                      (map-indexed (fn [i name] [(normalize-name name) i]))
                      header)
        find-index (fn [field]
                     (if-let [name (get columns field)]
                       (or (indexes (normalize-name name))
                           (throw (invalid (format "The CSV file has no \"%s\" column. Its columns are: %s"
                                                   name
                                                   (string/join ", " (map string/trim header)))
                                           {:column name
                                            :field field})))
                       (some indexes (column-names field))))]
    (cond-> (into {}
                  (keep (fn [field]
                          (when-let [i (find-index field)]
                            [field i])))
                  (keys column-names))
      ; debit and credit columns that were named win over an amount column
      ; found by its usual name
      (and (not (:amount columns))
           (or (:debit columns) (:credit columns)))
      (dissoc :amount))))

(defn- validate-columns
  [{:keys [transaction-date posted-date description amount debit credit] :as indexes}
   header]
  (let [missing (cond-> []
                  (not (or transaction-date posted-date)) (conj "a date")
                  (not description) (conj "a description")
                  (not (or amount (and debit credit))) (conj "an amount, or a debit and a credit"))]
    (when (seq missing)
      (throw (invalid (format "Couldn't find the CSV file's %s column. Its columns are: %s"
                              (string/join ", " missing)
                              (string/join ", " (map string/trim header)))
                      {:missing missing}))))
  indexes)

(defn- csv-date
  "Parses a date as yyyy-mm-dd, m/d/yyyy or m/d/yy, the forms US banks use"
  [value]
  (let [trimmed (string/trim (or value ""))]
    (when-not (string/blank? trimmed)
      (if-let [[y m d] (or (some-> (re-matches #"(\d{4})-(\d{1,2})-(\d{1,2})" trimmed)
                                   rest)
                           (when-let [[_ m d y] (re-matches #"(\d{1,2})/(\d{1,2})/(\d{2}|\d{4})" trimmed)]
                             [(cond->> y (= 2 (count y)) (str "20")) m d]))]
        (local-date y m d value)
        (throw (invalid (str "Invalid date: " value ". Expected yyyy-mm-dd or m/d/yyyy.")
                        {:value value}))))))

(defn- blank->zero
  [value]
  (if (string/blank? value) 0M (parse-amount value)))

(defn- csv-amount
  [row {:keys [amount debit credit]}]
  (if amount
    (parse-amount (get row amount))
    (- (blank->zero (get row credit))
       (blank->zero (get row debit)))))

(defn- csv-transaction
  [row indexes opts]
  (let [cell #(some->> (indexes %) (get row))]
    {:transaction-date (or (choose-date {:transaction-date (csv-date (cell :transaction-date))
                                         :posted-date (csv-date (cell :posted-date))}
                                        opts)
                           (throw (invalid "The transaction has no date" {})))
     :amount (csv-amount row indexes)
     :description (string/trim (or (cell :description) ""))}))

(defmethod parse* :csv
  [_ text {:keys [columns] :as opts}]
  (let [[header & rows] (remove #(every? string/blank? %)
                                (csv/read-csv text))]
    (when header
      (let [indexes (validate-columns (column-indexes header columns)
                                      header)]
        (vec (map-indexed (fn [i row]
                            (try
                              (csv-transaction row indexes opts)
                              (catch clojure.lang.ExceptionInfo e
                                ; rows are counted from the header, as in a spreadsheet
                                (throw (invalid (str "Row " (+ i 2) ": " (ex-message e))
                                                (assoc (ex-data e) :row (+ i 2)))))))
                          rows))))))

(defmethod parse* :default
  [format _ _]
  (throw (invalid (str "Unsupported bank file format: " format)
                  {:format format})))
