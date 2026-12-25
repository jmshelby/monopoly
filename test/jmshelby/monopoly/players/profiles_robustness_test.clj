(ns jmshelby.monopoly.players.profiles-robustness-test
  "Plays whole games with the built-in profiles (steady, the
  default, is covered elsewhere) to catch invalid actions and
  endless loops."
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.core :as core]
            [jmshelby.monopoly.test-seed :refer [seeded]]))

(use-fixtures :each seeded)

(def lineups
  [[:shark :cautious :impulsive :railroad-baron]
   [:shark :shark :shark]
   [:impulsive :impulsive :impulsive :impulsive]
   [:cautious :railroad-baron]
   [:railroad-baron :shark :impulsive :cautious :shark :impulsive]])

(deftest full-games-without-exceptions
  (doseq [lineup lineups
          _      (range 6)]
    (let [gs (core/rand-game-end-state lineup 1500)]
      (is (nil? (:exception gs))
          (str "Lineup " lineup " (game seed " (:seed gs) ") threw: " (get-in gs [:exception :message])
               " " (pr-str (get-in gs [:exception :ex-data])))))))
