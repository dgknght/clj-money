(ns clj-money.passkeys-test
  (:require [clojure.test :refer [is]]
            [clojure.string :as string]
            [java-time.api :as t]
            [jsonista.core :as json]
            [clj-factory.core :refer [factory]]
            [clj-money.entities :as entities]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.factories.user-factory]
            [clj-money.passkeys :as passkeys]
            [clj-money.software-authenticator :as authenticator]
            [clj-money.test-context :refer [with-context
                                            find-user]]
            [clj-money.test-helpers :refer [dbtest]]
            [clj-money.util :as util :refer [id=]]))

(def ^:private origin "https://www.mymoney.com")

(def ^:private config
  {:id "www.mymoney.com"
   :app-name "clj-money"
   :origin origin})

(def ^:private user-context
  [(factory :user {:user/email "john@doe.com"})
   (factory :user {:user/email "jane@doe.com"})])

(defn- register
  "Adds a passkey for the user, returning [credential passkey]"
  [user & {:as opts}]
  (let [{:keys [options pending]} (passkeys/start-registration config user)
        [credential response] (authenticator/create-credential
                                options
                                (merge {:origin origin} opts))]
    [credential
     (passkeys/finish-registration config {:user user
                                           :name "Laptop"
                                           :pending pending
                                           :response response})]))

(defn- authenticate
  [credential & {:as opts}]
  (let [{:keys [options pending]} (passkeys/start-authentication config)]
    (passkeys/finish-authentication
      config
      {:pending pending
       :response (authenticator/sign-in credential
                                        options
                                        (merge {:origin origin} opts))})))

(defn- passkey-count []
  (entities/count {} :entity-type :passkey))

(defn- public-key-options
  [json]
  (:publicKey (json/read-value json json/keyword-keys-object-mapper)))

(dbtest register-a-passkey
  (with-context user-context
    (let [user (find-user "john@doe.com")
          [credential passkey] (register user)
          saved (entities/find passkey)]
      (is (= {:passkey/name "Laptop"
              :passkey/credential-id (:id credential)
              :passkey/signature-count 0}
             (select-keys saved [:passkey/name
                                 :passkey/credential-id
                                 :passkey/signature-count])))
      (is (id= user (:passkey/user saved))
          "The passkey belongs to the user")
      (is (t/instant? (:passkey/created-at saved)))
      (is (nil? (:passkey/last-used-at saved))))))

(dbtest registration-options-require-a-verified-discoverable-credential
  (with-context user-context
    (let [options (-> (passkeys/start-registration config (find-user "john@doe.com"))
                      :options
                      public-key-options)]
      (is (= "www.mymoney.com" (get-in options [:rp :id])))
      (is (= {:residentKey "required"
              :userVerification "required"}
             (select-keys (:authenticatorSelection options)
                          [:residentKey :userVerification]))))))

(dbtest a-second-passkey-shares-the-users-handle
  (with-context user-context
    (let [user (find-user "john@doe.com")
          [credential] (register user)
          {:keys [options pending]} (passkeys/start-registration config user)
          options (public-key-options options)]
      (is (= [(:id credential)]
             (map :id (:excludeCredentials options)))
          "The browser is told not to use an authenticator that already has one")
      (is (= (:user-handle credential)
             (get-in options [:user :id])))
      (is (not (string/includes? (:request pending) (:id credential)))
          "The pending value leaves out the existing passkeys"))))

(dbtest sign-in-with-a-passkey
  (with-context user-context
    (let [user (find-user "john@doe.com")
          [credential passkey] (register user)
          _ (register (find-user "jane@doe.com"))
          result (authenticate credential :sign-count 5)
          used (entities/find passkey)]
      (is (id= user result)
          "The passkey's user is returned")
      (is (nil? (:user/password result)))
      (is (= 5 (:passkey/signature-count used)))
      (is (t/instant? (:passkey/last-used-at used))))))

(dbtest sign-in-with-a-synced-passkey
  (with-context user-context
    (let [user (find-user "john@doe.com")
          [credential] (register user)]
      (is (id= user (authenticate credential :sign-count 0)))
      (is (id= user (authenticate credential :sign-count 0))
          "An authenticator without a signature counter can be used repeatedly"))))

(dbtest reject-a-cloned-passkey
  (with-context user-context
    (let [[credential] (register (find-user "john@doe.com"))]
      (authenticate credential :sign-count 5)
      (is (nil? (authenticate credential :sign-count 5))
          "The signature counter must increase"))))

(dbtest reject-a-deleted-passkey
  (with-context user-context
    (let [[credential passkey] (register (find-user "john@doe.com"))]
      (entities/delete passkey)
      (is (nil? (authenticate credential))))))

(dbtest reject-another-site
  (with-context user-context
    (let [user (find-user "john@doe.com")
          [credential] (register user)]
      (is (nil? (authenticate credential :origin "https://www.evil.com"))
          "A sign-in from another origin is rejected")
      (is (nil? (second (register user :origin "https://www.evil.com")))
          "A registration from another origin is rejected")
      (is (= 1 (passkey-count))))))

(dbtest reject-an-unverified-user
  (with-context user-context
    (let [user (find-user "john@doe.com")
          [credential] (register user)]
      (is (nil? (authenticate credential :verified? false)))
      (is (nil? (second (register user :verified? false))))
      (is (= 1 (passkey-count))))))

(dbtest reject-a-signature-from-another-key
  (with-context user-context
    (let [[john] (register (find-user "john@doe.com"))
          [jane] (register (find-user "jane@doe.com"))]
      (is (nil? (authenticate (assoc john :key-pair (:key-pair jane)))))
      (is (nil? (authenticate (assoc john :user-handle (:user-handle jane))))
          "The credential must belong to the user the authenticator names"))))

(dbtest reject-a-response-to-another-challenge
  (with-context user-context
    (let [[credential] (register (find-user "john@doe.com"))
          {:keys [options]} (passkeys/start-authentication config)
          {:keys [pending]} (passkeys/start-authentication config)]
      (is (nil? (passkeys/finish-authentication
                  config
                  {:pending pending
                   :response (authenticator/sign-in credential options :origin origin)}))))))

(dbtest reject-an-expired-challenge
  (with-context user-context
    (let [user (find-user "john@doe.com")
          [credential] (register user)
          registration (passkeys/start-registration config user)
          authentication (passkeys/start-authentication config)
          later (t/plus (t/instant) (t/minutes 6))]
      (t/with-clock (t/fixed-clock later)
        (is (nil? (passkeys/finish-authentication
                    config
                    {:pending (:pending authentication)
                     :response (authenticator/sign-in credential
                                                      (:options authentication)
                                                      :origin origin)})))
        (is (nil? (passkeys/finish-registration
                    config
                    {:user user
                     :name "Phone"
                     :pending (:pending registration)
                     :response (second (authenticator/create-credential
                                         (:options registration)
                                         :origin origin))})))))))

(dbtest reject-a-registration-started-by-another-user
  (with-context user-context
    (let [{:keys [options pending]} (passkeys/start-registration
                                      config
                                      (find-user "john@doe.com"))
          [_ response] (authenticator/create-credential options :origin origin)]
      (is (nil? (passkeys/finish-registration config
                                              {:user (find-user "jane@doe.com")
                                               :name "Laptop"
                                               :pending pending
                                               :response response})))
      (is (zero? (passkey-count))))))

(dbtest reject-an-unreadable-response
  (with-context user-context
    (let [user (find-user "john@doe.com")]
      (doseq [response [nil "" "null" "{}" "not json" {:id 1}]]
        (is (nil? (passkeys/finish-authentication
                    config
                    {:pending (:pending (passkeys/start-authentication config))
                     :response response}))
            (str "Sign-in with " (pr-str response)))
        (is (nil? (passkeys/finish-registration
                    config
                    {:user user
                     :name "Laptop"
                     :pending (:pending (passkeys/start-registration config user))
                     :response response}))
            (str "Registration with " (pr-str response)))))))

(dbtest a-passkey-requires-a-name
  (with-context user-context
    (let [user (util/->entity-ref (find-user "john@doe.com"))]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"Validation failed"
                            (entities/put #:passkey{:user user
                                                    :name ""
                                                    :credential-id "abc"
                                                    :public-key "def"
                                                    :user-handle "ghi"
                                                    :signature-count 0
                                                    :created-at (t/instant)}))))))
