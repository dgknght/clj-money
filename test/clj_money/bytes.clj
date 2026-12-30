(ns clj-money.bytes
  "Creates and combines byte arrays"
  (:refer-clojure :exclude [concat])
  (:import [java.nio ByteBuffer]
           [java.security MessageDigest SecureRandom]))

(defn concat
  "Returns the contents of the byte arrays, or sequences of bytes, as one
  byte array"
  ^bytes [& arrays]
  (byte-array (mapcat seq arrays)))

(defn random
  "Returns the given number of random bytes"
  ^bytes [length]
  (let [bs (byte-array length)]
    (.nextBytes (SecureRandom.) bs)
    bs))

(defn zeros
  "Returns the given number of zero bytes"
  ^bytes [length]
  (byte-array length))

(defn from-string
  "Returns the UTF-8 encoding of the string"
  ^bytes [^String s]
  (.getBytes s "UTF-8"))

(defn from-int16
  "Returns the 2 byte, big-endian representation of the number"
  ^bytes [n]
  (.array (.putShort (ByteBuffer/allocate 2) (short n))))

(defn from-int32
  "Returns the 4 byte, big-endian representation of the number"
  ^bytes [n]
  (.array (.putInt (ByteBuffer/allocate 4) (int n))))

(defn from-big-integer
  "Returns the big-endian representation of the unsigned number, padded to
  the given length"
  ^bytes [^BigInteger n length]
  (byte-array (take-last length (concat (zeros length) (.toByteArray n)))))

(defn sha256
  "Returns the SHA-256 digest of the bytes"
  ^bytes [^bytes bs]
  (.digest (MessageDigest/getInstance "SHA-256") bs))
