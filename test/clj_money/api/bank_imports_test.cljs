(ns clj-money.api.bank-imports-test
  (:require [cljs.test :refer [deftest is]]
            [clj-money.api :as api]
            [clj-money.api.bank-imports :as bi]))

(deftest upload-a-bank-file
  (let [posted (atom nil)
        file #js {:name "checking.csv"}]
    (with-redefs [api/post-multipart (fn [url payload _opts]
                                       (reset! posted [url payload]))]
      (bi/create file
                 {:id 3}
                 :fallback-account {:id 7 :account/name "Uncategorized"}
                 :date-basis :posted
                 :invert? true
                 :columns {:amount "Amt" :description "Payee"}))
    (let [[url payload] @posted]
      (is (re-find #"/accounts/3/bank-imports$" url)
          "The file is posted for the account")
      (is (= {:file [file "checking.csv"]
              :fallback-account-id "7"
              :date-basis "posted"
              :invert "true"
              :amount-column "Amt"
              :description-column "Payee"}
             payload)
          "The options are sent as the form fields the server reads"))))

(deftest post-an-import
  (let [posted (atom nil)]
    (with-redefs [api/post (fn [url payload _opts]
                             (reset! posted [url payload]))]
      (bi/post {:id 11} (list {:index 0 :skip? true})))
    (let [[url payload] @posted]
      (is (re-find #"/bank-imports/11/post$" url))
      (is (= {:changes [{:index 0 :skip? true}]} payload)))))
