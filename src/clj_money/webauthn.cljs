(ns clj-money.webauthn
  "Asks the browser to create or use a passkey. The options come from the
  server, and the response goes back to it, as JSON strings (see
  clj-money.passkeys on the server).

  The compiler doesn't have externs for the newer parts of the API, so
  properties are looked up by string to survive advanced compilation."
  (:require [goog.object :as gobj]))

(defn- public-key-credential []
  (gobj/get js/window "PublicKeyCredential"))

(defn supported?
  "True if the browser can use passkeys here. It can't on a page that isn't
  served over https (or from localhost)."
  []
  (boolean (some-> (public-key-credential)
                   (gobj/get "parseCreationOptionsFromJSON"))))

(defn- parse-options
  [options-json parser]
  #js {"publicKey" (js-invoke (public-key-credential)
                              parser
                              (gobj/get (js/JSON.parse options-json)
                                        "publicKey"))})

(defn- error-message
  [error]
  (case (gobj/get error "name")
    ; also when the user has no passkey for this site; the browser doesn't
    ; say which
    "NotAllowedError" "The request was canceled or timed out."
    "InvalidStateError" "This device already has a passkey for your account."
    (str "Unable to use a passkey: " (gobj/get error "message"))))

(defn- request
  [method parser options-json {:keys [on-success on-error callback]
                               :or {callback identity}}]
  (-> (js/Promise.resolve options-json)
      (.then #(js-invoke (gobj/get js/navigator "credentials")
                         method
                         (parse-options % parser)))
      (.then js/JSON.stringify)
      (.then (fn [response]
               (callback)
               (on-success response))
             (fn [error]
               (callback)
               (on-error (error-message error))))))

(defn create
  "Creates a passkey, passing the response to :on-success, or a message for
  the user to :on-error"
  [options-json & {:as opts}]
  (request "create" "parseCreationOptionsFromJSON" options-json opts))

(defn authenticate
  "Signs the server's challenge with a passkey the user picks, passing the
  response to :on-success, or a message for the user to :on-error"
  [options-json & {:as opts}]
  (request "get" "parseRequestOptionsFromJSON" options-json opts))
