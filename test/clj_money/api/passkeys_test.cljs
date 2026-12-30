(ns clj-money.api.passkeys-test
  (:require [cljs.test :refer [deftest is]]
            [clj-money.api :as api]
            [clj-money.api.passkeys :as passkeys]))

(defn- capture-post
  [f]
  (let [captured (atom nil)]
    (with-redefs [api/post (fn [path resource _opts]
                             (reset! captured [path resource]))]
      (f))
    @captured))

(deftest create-posts-the-name-and-the-browsers-response
  (is (= ["/api/passkeys" {:passkey/name "Laptop"
                           :credential "{}"}]
         (capture-post #(passkeys/create {:passkey/name "Laptop"
                                          :other "ignored"}
                                         "{}")))))

(deftest signing-in-uses-the-unauthenticated-endpoints
  (is (= ["/oapi/passkey-authentications" {}]
         (capture-post #(passkeys/start-authentication))))
  (is (= ["/oapi/passkeys/authenticate" {:credential "{}"}]
         (capture-post #(passkeys/authenticate "{}")))))
