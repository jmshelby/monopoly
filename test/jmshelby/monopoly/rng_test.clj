(ns jmshelby.monopoly.rng-test
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.rng :as rng]
            [jmshelby.monopoly.core :as core]
            [jmshelby.monopoly.simulation :as sim]
            [clojure.core.async :as async]
            [clojure.string]))

(deftest matches-reference-mulberry32
  ;; First values of the reference JavaScript mulberry32 for seed 1
  (rng/with-seed 1
    (is (= [0.6270739405881613 0.002735721180215478 0.5274470399599522]
           [(rng/rand) (rng/rand) (rng/rand)]))))

(deftest same-seed-same-sequence
  (let [draw #(rng/with-seed %
                (vec (concat (repeatedly 5 rng/rand)
                             (repeatedly 5 (fn [] (rng/rand-int 6)))
                             [(rng/rand-nth [:a :b :c :d])
                              (rng/shuffle (range 10))
                              (rng/new-seed)])))]
    (is (= (draw 42) (draw 42)))
    (is (not= (draw 42) (draw 43)))))

(deftest values-stay-in-range
  (rng/with-seed 7
    (dotimes [_ 1000]
      (let [x (rng/rand)
            n (rng/rand-int 6)]
        (is (and (<= 0 x) (< x 1)))
        (is (and (<= 0 n) (< n 6)))))))

(deftest shuffle-is-a-permutation
  (rng/with-seed 3
    (dotimes [_ 50]
      (let [coll (range 20)
            out  (rng/shuffle coll)]
        (is (vector? out))
        (is (= (sort out) coll))))))

(deftest empty-and-single-item-collections
  (testing "seeded and unseeded behave the same"
    (doseq [r [nil (rng/make 1)]]
      (binding [rng/*rng* r]
        (is (= [] (rng/shuffle [])))
        (is (= [:a] (rng/shuffle [:a])))
        (is (= :a (rng/rand-nth [:a])))
        (is (thrown? IndexOutOfBoundsException (rng/rand-nth [])))))))

(deftest unbound-falls-back-to-core
  (is (nil? rng/*rng*))
  (is (<= 0 (rng/rand-int 6) 5))
  (is (= (sort [1 2 3]) (sort (rng/shuffle [1 2 3])))))

(deftest games-replay-from-their-seed
  (let [lineup [:impulsive :shark :steady :railroad-baron]
        a      (core/rand-game-end-state lineup 1500 {:seed 123})
        b      (core/rand-game-end-state lineup 1500 {:seed (:seed a)})]
    (is (= 123 (:seed a)))
    (is (= (:transactions a) (:transactions b))))
  (testing "a game started without a seed reports one that replays it"
    (let [a (core/rand-game-end-state 4 1500)
          b (core/rand-game-end-state 4 1500 {:seed (:seed a)})]
      (is (integer? (:seed a)))
      (is (= (:transactions a) (:transactions b)))))
  (testing "rand-game-state replays too"
    (is (= (:transactions (core/rand-game-state 3 200 {:seed 5}))
           (:transactions (core/rand-game-state 3 200 {:seed 5}))))))

(deftest reported-seed-is-the-one-used
  (let [a (core/rand-game-end-state 3 300 {:seed 4294967297})
        b (core/rand-game-end-state 3 300 {:seed 1})]
    (is (= 1 (:seed a)))
    (is (= (:transactions a) (:transactions b)))))

(deftest no-direct-core-randomness
  ;; Replays break silently if anything draws from clojure.core's
  ;; randomness, so everything must go through rng
  (let [pattern #"\((?:clojure\.core/)?(?:rand|rand-int|rand-nth|shuffle)[\s)]"
        files   (->> (file-seq (java.io.File. "src"))
                     (filter #(re-find #"\.clj[cs]?$" (.getName %)))
                     (remove #(= "rng.cljc" (.getName %))))]
    (is (seq files))
    (doseq [f files
            [n line] (map-indexed vector (clojure.string/split-lines (slurp f)))
            :when (re-find pattern line)]
      (is false (str "Use jmshelby.monopoly.rng, not clojure.core, at "
                     (.getPath f) ":" (inc n) ": " (clojure.string/trim line))))))

(deftest simulations-replay-from-a-master-seed
  (let [run (fn []
              (->> (sim/run-simulation 6 [:steady :shark :impulsive] 400 {:seed 11})
                   (async/into [])
                   async/<!!
                   (map (juxt :seed :seat-profiles :winner-id :transaction-count))
                   (sort-by first)))]
    (is (= 6 (count (run))))
    (is (= (run) (run)))))
