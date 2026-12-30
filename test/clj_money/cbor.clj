(ns clj-money.cbor
  "Encodes data as CBOR (https://cbor.io), the binary format in which an
  authenticator describes a credential"
  (:import [com.upokecenter.cbor CBORObject]))

(defn- ->cbor
  ^CBORObject [value]
  (if (map? value)
    (reduce-kv (fn [^CBORObject result k v]
                 (.Add result (->cbor k) (->cbor v)))
               (CBORObject/NewMap)
               value)
    (CBORObject/FromObject ^Object value)))

(defn encode
  "Returns the bytes for a number, string, byte array or map of them"
  ^bytes [value]
  (.EncodeToBytes (->cbor value)))
