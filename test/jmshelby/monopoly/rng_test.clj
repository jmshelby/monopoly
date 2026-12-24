(ns jmshelby.monopoly.rng-test
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.rng :as rng]
            [jmshelby.monopoly.core :as core]))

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
