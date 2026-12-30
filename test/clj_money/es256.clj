(ns clj-money.es256
  "Creates key pairs and signatures for ES256, the algorithm most passkeys
  use: ECDSA on the P-256 curve, with SHA-256"
  (:require [clj-money.bytes :as bytes])
  (:import [java.security KeyPair KeyPairGenerator Signature]
           [java.security.interfaces ECPublicKey]
           [java.security.spec ECGenParameterSpec]))

(defn key-pair
  "Returns a new key pair"
  []
  (.generateKeyPair
    (doto (KeyPairGenerator/getInstance "EC")
      (.initialize (ECGenParameterSpec. "secp256r1")))))

(defn public-point
  "Returns the coordinates of the public key as {:x bytes :y bytes}"
  [^KeyPair pair]
  (let [point (.getW ^ECPublicKey (.getPublic pair))]
    {:x (bytes/from-big-integer (.getAffineX point) 32)
     :y (bytes/from-big-integer (.getAffineY point) 32)}))

(defn sign
  "Returns the signature of the bytes"
  ^bytes [^KeyPair pair ^bytes content]
  (.sign (doto (Signature/getInstance "SHA256withECDSA")
           (.initSign (.getPrivate pair))
           (.update content))))
