(ns sketching.theta
  "Theta sketches of Datomic values.

  Every value hashes to a long between 0 and Long/MAX_VALUE. A sketch keeps the K smallest
  distinct hashes it has seen, and theta, the hash where it stopped keeping them. Every hash
  below theta is in the sketch, so the hashes it keeps are a uniform sample of the hash
  space below theta, and the count of distinct values is about

      hashes kept / (theta / Long/MAX_VALUE)

  Union, intersection and difference compare the hashes of two sketches below the smaller
  of their thetas, where both sketches are complete.

  A sketch is a map:

      {:k      4096
       :theta  9223372036854775807   ; Long/MAX_VALUE until the sketch is full
       :hashes #longs[...]}          ; sorted, distinct, all below theta"
  (:import (com.google.common.hash HashFunction Hashing)
           (java.nio ByteBuffer)
           (java.nio.charset StandardCharsets)
           (java.util ArrayList Arrays Date)))

(set! *warn-on-reflection* true)

(def K
  "Hashes a sketch keeps. Estimates are exact up to K distinct values and carry a relative
  standard error of 1/sqrt(K), about 1.6%, beyond that."
  4096)

;; ---- hashing

;; A value hashes as a type tag followed by its bytes, so "1" and 1 hash apart. Entity ids,
;; ref values and longs share a tag, so a ref attribute's values meet the entity ids of the
;; entities it points at.
(def ^:private tags
  {:long 1 :double 2 :string 3 :keyword 4 :boolean 5 :instant 6 :uuid 7 :other 8})

(defn- tagged ^bytes [tag ^bytes payload]
  (let [out (byte-array (inc (alength payload)))]
    (aset out 0 (byte (tags tag)))
    (System/arraycopy payload 0 out 1 (alength payload))
    out))

(defn- long-bytes ^bytes [^long x]
  (.array (.putLong (ByteBuffer/allocate 8) x)))

(defn- utf8 ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn value-bytes
  "The bytes `value` hashes from."
  ^bytes [value]
  (cond
    (int? value)           (tagged :long (long-bytes value))
    (string? value)        (tagged :string (utf8 value))
    (keyword? value)       (tagged :keyword (utf8 (str value)))
    (float? value)         (tagged :double (long-bytes (Double/doubleToLongBits (double value))))
    (boolean? value)       (tagged :boolean (byte-array [(if value 1 0)]))
    (instance? Date value) (tagged :instant (long-bytes (.getTime ^Date value)))
    (uuid? value)          (tagged :uuid (utf8 (str value)))
    :else                  (tagged :other (utf8 (pr-str value)))))

(def ^:private ^HashFunction murmur3 (Hashing/murmur3_128 9001))

(defn hash-of
  "`value`'s hash: the first half of its 128-bit MurmurHash3, shifted to be non-negative."
  ^long [value]
  (unsigned-bit-shift-right (.asLong (.hashBytes murmur3 (value-bytes value))) 1))

;; ---- building sketches

(defn- sorted-distinct ^longs [hashes]
  (long-array (sort (distinct hashes))))

(defn- kept
  "The sketch of `hashes`, sorted and distinct, that keeps at most `k` of those below
  `theta`. When more remain, theta drops to the first one it leaves out."
  [k ^long theta ^longs hashes]
  (let [below (long-array (filter #(< (long %) theta) hashes))]
    (if (<= (alength below) k)
      {:k k :theta theta :hashes below}
      {:k k :theta (aget below (int k)) :hashes (Arrays/copyOf below (int k))})))

(defn sketch
  "A sketch of `values`."
  ([values] (sketch K values))
  ([k values] (kept k Long/MAX_VALUE (sorted-distinct (map hash-of values)))))

(defn stored
  "A sketch from its parts as `sketching.sketches` stores them."
  [k theta hashes]
  {:k k :theta theta :hashes (sorted-distinct hashes)})

;; ---- reading sketches

(defn theta
  "Theta as a fraction of the hash space, from 0 to 1."
  ^double [s]
  (/ (double (:theta s)) Long/MAX_VALUE))

(defn retained
  "The number of hashes `s` keeps."
  ^long [s]
  (alength ^longs (:hashes s)))

(defn exact?
  "Whether `s` holds every hash it has seen."
  [s]
  (= Long/MAX_VALUE (:theta s)))

(defn estimate
  "The estimated number of distinct values in `s`."
  ^double [s]
  (/ (retained s) (theta s)))

(defn bounds
  "About a 95% interval around the estimate: two standard deviations of the number of hashes
  that land below theta."
  [s]
  (if (exact? s)
    [(estimate s) (estimate s)]
    (let [n (retained s)
          p (theta s)
          spread (/ (* 2 (Math/sqrt (* n (- 1 p)))) p)]
      [(max (double n) (- (estimate s) spread))
       (+ (estimate s) spread)])))

(defn membership
  "Whether `value` is in `s`. Below theta the sketch holds every hash, so the answer is
  :present or :absent. Above theta it is :unknown."
  [s value]
  (let [h (hash-of value)]
    (cond
      (>= h (long (:theta s)))                          :unknown
      (<= 0 (Arrays/binarySearch ^longs (:hashes s) h)) :present
      :else                                             :absent)))

;; ---- set operations

(defn- merged
  "The hashes of two sorted arrays that `keep?` accepts, in order. `keep?` is called with
  whether the hash is in `a` and whether it is in `b`."
  ^longs [^longs a ^longs b keep?]
  (let [out (ArrayList.)
        na (alength a)
        nb (alength b)]
    (loop [i 0 j 0]
      (cond
        (and (= i na) (= j nb))
        (long-array out)

        (or (= j nb) (and (< i na) (< (aget a i) (aget b j))))
        (do (when (keep? true false) (.add out (aget a i)))
            (recur (inc i) j))

        (or (= i na) (< (aget b j) (aget a i)))
        (do (when (keep? false true) (.add out (aget b j)))
            (recur i (inc j)))

        :else
        (do (when (keep? true true) (.add out (aget a i)))
            (recur (inc i) (inc j)))))))

(defn- combined [a b keep?]
  (kept (min (long (:k a)) (long (:k b)))
        (min (long (:theta a)) (long (:theta b)))
        (merged (:hashes a) (:hashes b) keep?)))

(defn union [a b]
  (combined a b (fn [in-a in-b] (or in-a in-b))))

(defn intersection [a b]
  (combined a b (fn [in-a in-b] (and in-a in-b))))

(defn difference
  "The values of `a` that `b` lacks."
  [a b]
  (combined a b (fn [in-a in-b] (and in-a (not in-b)))))

(defn overlap
  "The estimated share of `a`'s values that are also in `b`, from 0 to 1."
  ^double [a b]
  (let [n (estimate a)]
    (if (zero? n)
      0.0
      (min 1.0 (/ (estimate (intersection a b)) n)))))
