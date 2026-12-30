(ns clj-money.webauthn-test
  (:require [cljs.test :refer [deftest is async]]
            [goog.object :as gobj]
            [clj-money.webauthn :as webauthn]))

(defn- with-browser
  "Calls f, which returns a promise, with stand-ins for the browser's
  WebAuthn API, then restores what was there. The credentials function
  receives the method name and its options."
  [credentials f]
  (let [window (gobj/get js/globalThis "window")
        navigator (js/Object.getOwnPropertyDescriptor js/globalThis "navigator")
        parse (fn [options] #js {"parsed" (gobj/get options "challenge")})]
    (gobj/set js/globalThis
              "window"
              #js {"PublicKeyCredential" #js {"parseCreationOptionsFromJSON" parse
                                              "parseRequestOptionsFromJSON" parse}})
    (js/Object.defineProperty
      js/globalThis
      "navigator"
      #js {:configurable true
           :value #js {"credentials" #js {"create" (partial credentials "create")
                                          "get" (partial credentials "get")}}})
    (.finally (f)
              (fn []
                (if window
                  (gobj/set js/globalThis "window" window)
                  (js-delete js/globalThis "window"))
                (if navigator
                  (js/Object.defineProperty js/globalThis "navigator" navigator)
                  (js-delete js/globalThis "navigator"))))))

(def ^:private options "{\"publicKey\":{\"challenge\":\"abc\"}}")

(defn- request
  "Returns a promise of the calls made to the browser and the result"
  [f respond]
  (let [calls (atom [])
        result (atom nil)]
    (.then (with-browser
             (fn [method opts]
               (swap! calls conj [method (js->clj opts)])
               (respond))
             #(f options
                 :on-success (fn [r] (reset! result [:success r]))
                 :on-error (fn [m] (reset! result [:error m]))))
           (fn [] [@calls @result]))))

(defn- named-error
  [error-name]
  (doto (js/Error. "details")
    (gobj/set "name" error-name)))

(deftest pass-the-browsers-response-as-json
  (async done
    (-> (request webauthn/create
                 #(js/Promise.resolve #js {"toJSON" (constantly #js {"id" "xyz"})}))
        (.then (fn [[calls result]]
                 (is (= [["create" {"publicKey" {"parsed" "abc"}}]] calls))
                 (is (= [:success "{\"id\":\"xyz\"}"] result))))
        (.finally done))))

(deftest report-a-canceled-sign-in
  (async done
    (-> (request webauthn/authenticate
                 #(js/Promise.reject (named-error "NotAllowedError")))
        (.then (fn [[calls result]]
                 (is (= ["get"] (map first calls)))
                 (is (= [:error "The request was canceled or timed out."] result))))
        (.finally done))))

(deftest report-a-device-that-already-has-a-passkey
  (async done
    (-> (request webauthn/create
                 #(js/Promise.reject (named-error "InvalidStateError")))
        (.then (fn [[_ result]]
                 (is (= [:error "This device already has a passkey for your account."]
                        result))))
        (.finally done))))
