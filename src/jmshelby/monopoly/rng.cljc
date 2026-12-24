(ns jmshelby.monopoly.rng
  "Seedable randomness for the engine and players.

  Bind *rng* (see with-seed) and every function here draws from
  that generator, so a game played under the same seed replays
  exactly (on the same platform). Unbound, they fall back to
  clojure.core's own randomness.

  The generator is mulberry32: small, fast, pure Clojure, and
  the same on the JVM and in ClojureScript."
  (:refer-clojure :exclude [rand rand-int rand-nth shuffle])
  #?(:cljs (:require-macros [jmshelby.monopoly.rng])))

(def ^:dynamic *rng*
  "The current generator (from make), or nil for clojure.core
  randomness."
  nil)

(def ^:private two-32 4294967296)

#?(:clj
   (defn- u32 [x] (bit-and x 0xFFFFFFFF)))

#?(:clj
   (defn- imul [a b] (u32 (unchecked-multiply (long a) (long b)))))

(defn- next-u32
  "Advance the generator and return its next value, an
  unsigned 32 bit integer."
  [state]
  #?(:clj
     (let [a (u32 (unchecked-add (long @state) 0x6D2B79F5))
           _ (vreset! state a)
           t (imul (bit-xor a (bit-shift-right a 15)) (bit-or a 1))
           t (u32 (bit-xor t (u32 (unchecked-add
                                   t
                                   (imul (bit-xor t (bit-shift-right t 7))
                                         (bit-or t 61))))))]
       (u32 (bit-xor t (bit-shift-right t 14))))
     :cljs
     (let [a (bit-or (+ @state 0x6D2B79F5) 0)
           _ (vreset! state a)
           t (js/Math.imul (bit-xor a (unsigned-bit-shift-right a 15))
                           (bit-or a 1))
           t (bit-xor t (+ t (js/Math.imul (bit-xor t (unsigned-bit-shift-right t 7))
                                           (bit-or t 61))))]
       (unsigned-bit-shift-right (bit-xor t (unsigned-bit-shift-right t 14)) 0))))

(defn normalize
  "The seed a generator actually uses: any integer, reduced to
  the unsigned 32 bit range (so 4294967297 and 1 are the same
  seed). Report this one, so a reported seed always replays."
  [seed]
  #?(:clj  (u32 (long seed))
     :cljs (unsigned-bit-shift-right seed 0)))

(defn make
  "A new generator from an integer seed (see normalize)."
  [seed]
  #?(:clj  (volatile! (normalize seed))
     :cljs (volatile! (bit-or seed 0))))

(defn rand
  "Like clojure.core/rand, from *rng* when bound."
  ([] (if-let [r *rng*]
        (/ (next-u32 r) #?(:clj (double two-32) :cljs two-32))
        (clojure.core/rand)))
  ([n] (* n (rand))))

(defn rand-int
  "Like clojure.core/rand-int, from *rng* when bound."
  [n]
  (if *rng*
    #?(:clj  (long (rand n))
       :cljs (js/Math.floor (rand n)))
    (clojure.core/rand-int n)))

(defn rand-nth
  "Like clojure.core/rand-nth, from *rng* when bound."
  [coll]
  (nth coll (rand-int (count coll))))

(defn shuffle
  "Like clojure.core/shuffle (returns a vector), from *rng*
  when bound."
  [coll]
  (if *rng*
    (loop [v (vec coll)
           i (dec (count v))]
      (if (pos? i)
        (let [j (rand-int (inc i))]
          (recur (assoc v i (v j) j (v i)) (dec i)))
        v))
    (clojure.core/shuffle coll)))

(defn new-seed
  "A seed for a new generator: drawn from *rng* when bound, so
  child seeds are reproducible, otherwise random."
  []
  (if-let [r *rng*]
    (next-u32 r)
    #?(:clj  (long (clojure.core/rand two-32))
       :cljs (js/Math.floor (clojure.core/rand two-32)))))

#?(:clj
   (defmacro with-seed
     "Run body with *rng* bound to a new generator from seed."
     [seed & body]
     `(binding [*rng* (make ~seed)]
        ~@body)))
