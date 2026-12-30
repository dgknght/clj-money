(ns clj-money.api.passkeys-test
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [clojure.string :as string]
            [java-time.api :as t]
            [ring.mock.request :as req]
            [dgknght.app-lib.web :refer [path]]
            [dgknght.app-lib.test-assertions]
            [clj-money.entities :as entities]
            [clj-money.entities.ref]
            [clj-money.db.ref]
            [clj-money.software-authenticator :as authenticator]
            [clj-money.test-helpers :refer [reset-db]]
            [clj-money.api.test-helper :refer [parse-body
                                               request]]
            [clj-money.test-context :refer [with-context
                                            find-user]]
            [clj-money.web.test-handler :refer [app]]))

(use-fixtures :each reset-db)

(def ^:private origin "https://www.mymoney.com")

(def ^:private user-ctx
  [#:user{:email "john@doe.com"
          :first-name "John"
          :last-name "Doe"
          :password "please01"}
   #:user{:email "jane@doe.com"
          :first-name "Jane"
          :last-name "Doe"
          :password "please01"}])

(defn- session-cookie
  [res]
  (some->> (get-in res [:headers "Set-Cookie"])
           (filter #(string/starts-with? % "ring-session="))
           first
           (re-find #"^[^;]+")))

(defn- call
  [method path & {:keys [cookie] :as opts}]
  (-> (apply request method path (mapcat identity (dissoc opts :cookie)))
      (cond-> cookie (req/header "cookie" cookie))
      app
      parse-body))

(defn- register
  "Returns [credential response session-cookie] from adding a passkey"
  [user passkey-name]
  (let [started (call :post (path :api :passkey-registrations) :user user)
        cookie (session-cookie started)
        [credential response] (authenticator/create-credential
                                (get-in started [:parsed-body :options])
                                :origin origin)]
    [credential
     (call :post (path :api :passkeys)
           :user user
           :cookie cookie
           :body {:passkey/name passkey-name
                  :credential response})
     cookie]))

(defn- start-sign-in []
  (let [started (call :post (path :oapi :passkey-authentications))]
    {:cookie (session-cookie started)
     :options (get-in started [:parsed-body :options])}))

(defn- sign-in
  [credential]
  (let [{:keys [cookie options]} (start-sign-in)]
    (call :post (path :oapi :passkeys :authenticate)
          :cookie cookie
          :body {:credential (authenticator/sign-in credential options :origin origin)})))

(deftest a-user-adds-a-passkey-and-signs-in-with-it
  (with-context user-ctx
    (let [[credential created] (register (find-user "john@doe.com") "Laptop")]
      (is (http-created? created))
      (is (= #{:id :passkey/name :passkey/created-at}
             (set (keys (:parsed-body created))))
          "The keys aren't returned")
      (let [{:keys [parsed-body] :as res} (sign-in credential)]
        (is (http-created? res))
        (is (= "john@doe.com" (get-in parsed-body [:user :user/email])))
        (is (http-success? (-> (request :get (path :api :users :me))
                               (req/header "Authorization"
                                           (str "Bearer " (:auth-token parsed-body)))
                               app))
            "The token authenticates API requests")))))

(deftest the-pending-value-is-removed-from-the-session
  (with-context user-ctx
    (let [[_ created cookie] (register (find-user "john@doe.com") "Laptop")]
      (is (session-cookie created))
      (is (not= cookie (session-cookie created))
          "The session cookie is replaced"))))

(deftest a-sign-in-needs-the-session-it-was-started-in
  (with-context user-ctx
    (let [[credential] (register (find-user "john@doe.com") "Laptop")
          {:keys [options]} (start-sign-in)
          body {:credential (authenticator/sign-in credential options :origin origin)}]
      (is (http-bad-request? (call :post (path :oapi :passkeys :authenticate)
                                   :body body))
          "A sign-in without a session is rejected")
      (is (http-bad-request? (call :post (path :oapi :passkeys :authenticate)
                                   :cookie (:cookie (start-sign-in))
                                   :body body))
          "A sign-in with another session is rejected"))))

(deftest a-passkey-needs-a-name
  (with-context user-ctx
    (let [[_ res] (register (find-user "john@doe.com") "")]
      (is (http-bad-request? res))
      (is (zero? (entities/count {} :entity-type :passkey))))))

(defn- passkey
  [email passkey-name]
  #:passkey{:user email
            :name passkey-name
            :credential-id (str passkey-name "-id")
            :public-key "public-key"
            :user-handle (str email "-handle")
            :signature-count 0
            :created-at (t/instant)})

(def ^:private passkey-ctx
  (conj user-ctx
        (passkey "john@doe.com" "Laptop")
        (passkey "jane@doe.com" "Phone")))

(defn- find-passkey
  [passkey-name]
  (entities/find-by {:passkey/name passkey-name}))

(deftest a-user-lists-their-own-passkeys
  (with-context passkey-ctx
    (let [{:keys [parsed-body] :as res} (call :get (path :api :passkeys)
                                              :user (find-user "john@doe.com"))]
      (is (http-success? res))
      (is (= ["Laptop"] (map :passkey/name parsed-body)))
      (is (= #{:id :passkey/name :passkey/created-at}
             (set (keys (first parsed-body))))
          "The keys aren't returned"))))

(deftest a-user-deletes-a-passkey
  (with-context passkey-ctx
    (is (http-no-content? (call :delete (path :api :passkeys (:id (find-passkey "Laptop")))
                                :user (find-user "john@doe.com"))))
    (is (nil? (find-passkey "Laptop")))))

(deftest a-user-cannot-delete-anothers-passkey
  (with-context passkey-ctx
    (is (http-not-found? (call :delete (path :api :passkeys (:id (find-passkey "Phone")))
                               :user (find-user "john@doe.com"))))
    (is (find-passkey "Phone"))))

(deftest managing-passkeys-requires-authentication
  (with-context passkey-ctx
    (is (http-unauthorized? (call :get (path :api :passkeys))))
    (is (http-unauthorized? (call :post (path :api :passkey-registrations))))
    (is (http-unauthorized? (call :post (path :api :passkeys) :body {})))
    (is (http-unauthorized? (call :delete (path :api :passkeys (:id (find-passkey "Laptop"))))))
    (is (find-passkey "Laptop"))))
