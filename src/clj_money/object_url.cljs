(ns clj-money.object-url
  (:require [clojure.core.async :as a]))

(defn- revoke
  [url]
  (js/URL.revokeObjectURL url))

(defn create
  [blob]
  (let [url (js/URL.createObjectURL blob)]
    (a/go
      (a/<! (a/timeout 60000))
      (revoke url))
    url))

(defn download
  "Prompts the browser to save the blob as a file with the given name"
  [blob file-name]
  (let [a (.createElement js/document "a")]
    (set! (.-href a) (create blob))
    (set! (.-download a) file-name)
    (.click a)))
