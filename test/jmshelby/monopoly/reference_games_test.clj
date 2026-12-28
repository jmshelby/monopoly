(ns jmshelby.monopoly.reference-games-test
  "Plays a few seeded games and checks that they go exactly as they
  did when these numbers were saved. Changes that should only make the
  engine faster must keep them the same.

  If you change the rules or how a strategy plays, new numbers are
  expected: check that the change is what you meant, then paste in
  what the failing test reports."
  (:require [clojure.test :refer [deftest is testing]]
            [jmshelby.monopoly.core :as core]))

(def games
  "Players and seed -> number of transactions, and a hash of them all"
  {[[:steady :cautious :impulsive :shark] 1] [633 274450859]
   [[:steady :cautious :impulsive :shark] 2] [555 -1954593973]
   [[:shark :shark] 3] [745 -1957460073]
   [[:railroad-baron :shark :steady] 4] [643 1649045335]
   [[:railroad-baron :railroad-baron :impulsive :cautious :steady] 5] [1261 -899263224]
   [[:railroad-baron :railroad-baron :railroad-baron :railroad-baron :cautious :cautious] 6] [2600 -542210984]})

(defn- play [[players seed]]
  (let [transactions (:transactions (core/rand-game-end-state players 1500 {:seed seed}))]
    [(count transactions) (hash transactions)]))

(deftest seeded-games-play-out-the-same
  (doseq [[game expected] games]
    (testing (pr-str game)
      (is (= expected (play game))))))
