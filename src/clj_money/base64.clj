(ns clj-money.base64
  (:import java.util.Base64))

(defn encode
  "Returns the bytes base64-encoded"
  [^bytes content]
  (.encodeToString (Base64/getEncoder) content))

(defn encode-url
  "Returns the bytes encoded with the URL-safe alphabet, without padding"
  [^bytes content]
  (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) content))

(defn decode-url
  "Returns the bytes from a string encoded with the URL-safe alphabet"
  ^bytes [^String encoded]
  (.decode (Base64/getUrlDecoder) encoded))
