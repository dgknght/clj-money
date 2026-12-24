(ns clj-money.bank-files-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as string]
            [java-time.api :as t]
            [clj-money.bank-files :as bank-files]))

(def ^:private ofx-1
  "OFX 1.x (SGML), as a QFX download has it: leaf elements have no closing
  tags"
  (string/join
    "\r\n"
    ["OFXHEADER:100"
     "DATA:OFXSGML"
     "VERSION:102"
     "SECURITY:NONE"
     "ENCODING:USASCII"
     "CHARSET:1252"
     "COMPRESSION:NONE"
     "OLDFILEUID:NONE"
     "NEWFILEUID:NONE"
     ""
     "<OFX>"
     "<SIGNONMSGSRSV1><SONRS><STATUS><CODE>0<SEVERITY>INFO</STATUS>"
     "<DTSERVER>20260302120000.000<LANGUAGE>ENG"
     "<INTU.BID>3000</SONRS></SIGNONMSGSRSV1>"
     "<CREDITCARDMSGSRSV1><CCSTMTTRNRS><TRNUID>0"
     "<CCSTMTRS><CURDEF>USD<CCACCTFROM><ACCTID>1234</CCACCTFROM>"
     "<BANKTRANLIST><DTSTART>20260201<DTEND>20260302"
     "<STMTTRN>"
     "<TRNTYPE>DEBIT"
     "<DTPOSTED>20260203120000.000[-5:EST]"
     "<DTUSER>20260202120000.000[-5:EST]"
     "<TRNAMT>-45.67"
     "<FITID>2026020324692166033100003421557"
     "<NAME>KROGER #123"
     "<MEMO>Groceries"
     "</STMTTRN>"
     "<STMTTRN>"
     "<TRNTYPE>CREDIT"
     "<DTPOSTED>20260215"
     "<TRNAMT>500.00"
     "<FITID>2026021500000000000000000000002"
     "<MEMO>PAYMENT - THANK YOU"
     "</STMTTRN>"
     "<STMTTRN>"
     "<TRNTYPE>DEBIT"
     "<DTPOSTED>20260220"
     "<TRNAMT>-12.00"
     "<FITID>3"
     "<NAME>BARNES &amp; NOBLE"
     "</BANKTRANLIST>"
     "<LEDGERBAL><BALAMT>-1234.56<DTASOF>20260302</LEDGERBAL>"
     "</CCSTMTRS></CCSTMTTRNRS></CREDITCARDMSGSRSV1>"
     "</OFX>"]))

(def ^:private ofx-2
  "OFX 2.x (XML)"
  "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"no\"?>
<?OFX OFXHEADER=\"200\" VERSION=\"220\" SECURITY=\"NONE\" OLDFILEUID=\"NONE\" NEWFILEUID=\"NONE\"?>
<OFX>
  <BANKMSGSRSV1>
    <STMTTRNRS>
      <STMTRS>
        <CURDEF>USD</CURDEF>
        <BANKTRANLIST>
          <DTSTART>20260101</DTSTART>
          <DTEND>20260131</DTEND>
          <STMTTRN>
            <TRNTYPE>DEP</TRNTYPE>
            <DTPOSTED>20260115000000</DTPOSTED>
            <TRNAMT>1500.00</TRNAMT>
            <FITID>A1</FITID>
            <NAME>ACME PAYROLL</NAME>
          </STMTTRN>
          <STMTTRN>
            <TRNTYPE>DEBIT</TRNTYPE>
            <DTPOSTED>20260116000000</DTPOSTED>
            <TRNAMT>-80.25</TRNAMT>
            <FITID>A2</FITID>
            <NAME>CITY WATER &amp; SEWER</NAME>
            <MEMO>Online payment</MEMO>
          </STMTTRN>
        </BANKTRANLIST>
      </STMTRS>
    </STMTTRNRS>
  </BANKMSGSRSV1>
</OFX>")

(deftest read-the-format-from-the-content
  (is (= :ofx (bank-files/format-of ofx-1)))
  (is (= :ofx (bank-files/format-of ofx-2)))
  (is (= :ofx (bank-files/format-of "<OFX><BANKMSGSRSV1></BANKMSGSRSV1></OFX>"))
      "An OFX file without headers is recognized by its root element")
  (is (= :csv (bank-files/format-of "Date,Description,Amount\n")))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"QIF files are not supported"
                        (bank-files/format-of "!Type:Bank\nD01/02/2026\nT-12.00\n^\n"))))

(deftest parse-ofx-1
  (is (= [{:transaction-date (t/local-date 2026 2 2)
           :amount -45.67M
           :description "KROGER #123"
           :fit-id "2026020324692166033100003421557"}
          {:transaction-date (t/local-date 2026 2 15)
           :amount 500.00M
           :description "PAYMENT - THANK YOU"
           :fit-id "2026021500000000000000000000002"}
          {:transaction-date (t/local-date 2026 2 20)
           :amount -12.00M
           :description "BARNES & NOBLE"
           :fit-id "3"}]
         (bank-files/parse ofx-1))
      "Each transaction is read, using the memo when there's no name, and a transaction without a closing tag ends at the end of the list"))

(deftest parse-ofx-2
  (is (= [{:transaction-date (t/local-date 2026 1 15)
           :amount 1500.00M
           :description "ACME PAYROLL"
           :fit-id "A1"}
          {:transaction-date (t/local-date 2026 1 16)
           :amount -80.25M
           :description "CITY WATER & SEWER"
           :fit-id "A2"}]
         (bank-files/parse ofx-2))))

(deftest choose-the-posted-date
  (is (= [(t/local-date 2026 2 3)
          (t/local-date 2026 2 15)
          (t/local-date 2026 2 20)]
         (map :transaction-date
              (bank-files/parse ofx-1 :date-basis :posted)))))

(deftest invert-the-amounts
  (is (= [45.67M -500.00M 12.00M]
         (map :amount (bank-files/parse ofx-1 :invert? true)))))

(deftest an-ofx-transaction-must-have-a-posted-date
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"no DTPOSTED"
                        (bank-files/parse "<OFX><BANKTRANLIST><STMTTRN><TRNAMT>1.00<FITID>1</STMTTRN></BANKTRANLIST></OFX>"))))

(def ^:private chase-card-csv
  "Card,Transaction Date,Post Date,Description,Category,Type,Amount,Memo
1234,03/01/2026,03/02/2026,STARBUCKS STORE 123,Food & Drink,Sale,-5.75,
1234,03/04/2026,03/04/2026,\"AMAZON.COM, INC\",Shopping,Sale,-23.99,
1234,03/10/2026,03/10/2026,Payment Thank You-Mobile,,Payment,250.00,
")

(deftest parse-a-csv-with-a-signed-amount
  (is (= [{:transaction-date (t/local-date 2026 3 1)
           :amount -5.75M
           :description "STARBUCKS STORE 123"}
          {:transaction-date (t/local-date 2026 3 4)
           :amount -23.99M
           :description "AMAZON.COM, INC"}
          {:transaction-date (t/local-date 2026 3 10)
           :amount 250.00M
           :description "Payment Thank You-Mobile"}]
         (bank-files/parse chase-card-csv))
      "The columns are found by their usual names")
  (is (= [(t/local-date 2026 3 2)
          (t/local-date 2026 3 4)
          (t/local-date 2026 3 10)]
         (map :transaction-date
              (bank-files/parse chase-card-csv :date-basis :posted)))))

(def ^:private capital-one-card-csv
  "\uFEFFTransaction Date,Posted Date,Card No.,Description,Category,Debit,Credit
2026-03-01,2026-03-02,1234,SHELL OIL 5744,Gas/Automotive,41.20,
2026-03-05,2026-03-05,1234,CAPITAL ONE MOBILE PYMT,Payment/Credit,,300.00
")

(deftest parse-a-csv-with-debit-and-credit-columns
  (is (= [{:transaction-date (t/local-date 2026 3 1)
           :amount -41.20M
           :description "SHELL OIL 5744"}
          {:transaction-date (t/local-date 2026 3 5)
           :amount 300.00M
           :description "CAPITAL ONE MOBILE PYMT"}]
         (bank-files/parse capital-one-card-csv))
      "A debit is money out of the account and a credit money into it, and a byte order mark is ignored"))

(deftest parse-a-csv-with-only-a-posting-date
  (is (= [{:transaction-date (t/local-date 2026 1 5)
           :amount -1200.00M
           :description "RENT"}]
         (bank-files/parse "Details,Posting Date,Description,Amount,Type,Balance,Check or Slip #
DEBIT,1/5/26,RENT,\"-1,200.00\",ACH_DEBIT,3000.00,
"))
      "The posted date is used when there's no transaction date, and m/d/yy dates and grouped digits are read"))

(deftest name-the-columns
  (let [csv "When,Who,Out,In\n2026-04-01,Corner Store,$12.50,\n2026-04-02,Paycheck,,(5.00)\n"]
    (is (= [{:transaction-date (t/local-date 2026 4 1)
             :amount -12.50M
             :description "Corner Store"}
            {:transaction-date (t/local-date 2026 4 2)
             :amount -5.00M
             :description "Paycheck"}]
           (bank-files/parse csv :columns {:transaction-date "when"
                                           :description "Who"
                                           :debit "Out"
                                           :credit "In"}))
        "Names match in any case, and an amount in parentheses is negative")
    (is (= [-1.00M]
           (map :amount
                (bank-files/parse "Date,Description,Amount,Debit,Credit\n2026-01-01,X,5.00,1.00,\n"
                                  :columns {:debit "Debit" :credit "Credit"})))
        "Named debit and credit columns are used over an amount column found by its usual name")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"no \"Payee\" column. Its columns are: When, Who, Out, In"
                          (bank-files/parse csv :columns {:description "Payee"})))))

(deftest a-csv-must-have-the-needed-columns
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Couldn't find the CSV file's a description, an amount, or a debit and a credit column"
                        (bank-files/parse "Date,Memo\n2026-01-01,x\n"))))

(deftest report-the-row-that-cant-be-read
  (let [e (try
            (bank-files/parse "Date,Description,Amount\n2026-01-01,A,1.00\n2026-13-01,B,2.00\n")
            nil
            (catch clojure.lang.ExceptionInfo e e))]
    (is (re-find #"^Row 3: Invalid date: 2026-13-01" (ex-message e)))
    (is (= {::bank-files/error ::bank-files/invalid
            :row 3
            :value "2026-13-01"}
           (ex-data e))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"Row 2: Invalid amount: abc"
                        (bank-files/parse "Date,Description,Amount\n2026-01-01,A,abc\n"))))

(deftest parse-an-empty-csv
  (is (empty? (bank-files/parse "")))
  (is (empty? (bank-files/parse "Date,Description,Amount\n\n"))))
