(ns jmshelby.monopoly.players.profile-stats-test
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.core :as core]
            [jmshelby.monopoly.simulation :as sim]))

(defn- result
  "Minimal analyzed game outcome for calculate-statistics"
  [seats winner]
  {:has-winner                      (some? winner)
   :winner-id                       (when winner "A")
   :winner-profile                  winner
   :seat-profiles                   seats
   :transaction-count               100
   :active-player-count             (if winner 1 2)
   :auction-initiated-count         0
   :auction-completed-count         0
   :auction-passed-count            0
   :purchase-count                  0
   :property-declined-auction-count 0
   :bankruptcy-auction-count        0})

(deftest profile-stats-math
  (let [results [(result [:shark :steady :steady :steady] :shark)
                 (result [:shark :steady :steady :steady] :steady)
                 (result [:shark :steady :steady :steady] :steady)
                 (result [:shark :steady :steady :steady] nil)]
        stats   (->> (sim/calculate-statistics results 4 1000)
                     :profile-stats
                     (map (juxt :profile identity))
                     (into {}))]
    (testing "seat counts include every seat a profile sat in"
      (is (= 4 (get-in stats [:shark :seats])))
      (is (= 12 (get-in stats [:steady :seats]))))
    (testing "each game won adds exactly one win, even across duplicate seats"
      (is (= 1 (get-in stats [:shark :wins])))
      (is (= 2 (get-in stats [:steady :wins]))))
    (testing "per-seat win rate and fair share"
      (is (== 25.0 (get-in stats [:shark :win-rate])))
      (is (< (Math/abs (- (/ 200.0 12) (get-in stats [:steady :win-rate]))) 1e-9))
      (is (== 25.0 (get-in stats [:steady :fair-rate])))
      (is (== 1.0 (get-in stats [:shark :vs-fair])))
      (is (< (Math/abs (- (/ 2.0 3) (get-in stats [:steady :vs-fair]))) 1e-9)))))

(deftest unknown-profile-at-game-creation
  (is (thrown? clojure.lang.ExceptionInfo
               (core/init-game-state [:shark :not-a-profile]))))
