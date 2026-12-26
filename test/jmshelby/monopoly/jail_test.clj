(ns jmshelby.monopoly.jail-test
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.core :as core]
            [jmshelby.monopoly.rng :as rng]
            [jmshelby.monopoly.util :as util]
            [jmshelby.monopoly.test-seed :refer [seeded seeds]]))

(use-fixtures :each seeded)

(defn- decide
  "Rolls whenever it can, in jail or out, and declines the rest"
  [_game-state _player-id method {:keys [actions-available]}]
  (if (= :take-turn method)
    {:action (or (some actions-available [:jail/roll :roll]) :done)}
    {:action :decline}))

(defn- jailed-game
  "Three players, with A (whose turn it is) in jail"
  []
  (-> (core/init-game-state (repeat 3 {:function decide}))
      (assoc-in [:players 0 :cell-residency] 10)
      (assoc-in [:players 0 :jail-spell] {:cause [:cell :go-to-jail] :dice-rolls []})))

(defn- offered
  "The actions the current player is offered next"
  [game-state]
  (let [seen (atom nil)
        idx  (:player-index (util/current-player game-state))]
    (core/advance-board
     (assoc-in game-state [:players idx :function]
               (fn [_ _ method params]
                 (when (= :take-turn method)
                   (reset! seen (:actions-available params)))
                 {:action :done})))
    @seen))

(defn- turn-of [game-state]
  (get-in game-state [:current-turn :player]))

(deftest doubles-out-of-jail-earn-no-extra-roll
  (with-redefs [util/roll-dice (constantly [5 5])]
    (let [escaped (core/advance-board (jailed-game))]
      (testing "the player gets out and moves the roll"
        (is (nil? (get-in escaped [:players 0 :jail-spell])))
        (is (= 20 (get-in escaped [:players 0 :cell-residency]))))
      (testing "it's still their turn, but they can't roll"
        (is (= "A" (turn-of escaped)))
        (is (contains? (offered escaped) :done))
        (is (not (contains? (offered escaped) :roll))))
      (testing "the next player's doubles still earn another roll"
        (let [next-turn (core/advance-board escaped)
              rolled    (core/advance-board next-turn)]
          (is (= "B" (turn-of next-turn) (turn-of rolled)))
          (is (= [[5 5]] (get-in rolled [:current-turn :dice-rolls])))
          (is (contains? (offered rolled) :roll)))))))

(deftest escaping-straight-back-to-jail-skips-nobody
  (testing "6-6 lands on chance, which sends the player back to jail"
    (let [before       (jailed-game)
          go-to-jail   (->> (get-in before [:board :cards])
                            (filter #(= :incarcerate (:card/effect %)))
                            first)
          after        (with-redefs [util/roll-dice (constantly [6 6])]
                         (core/advance-board
                          (assoc-in before [:card-queue :chance] [go-to-jail])))]
      (is (= 10 (get-in after [:players 0 :cell-residency])))
      (is (some? (get-in after [:players 0 :jail-spell])))
      (is (= "B" (turn-of after)))
      (is (contains? (offered after) :roll)))))

(deftest doubles-after-paying-bail-earn-another-roll
  (with-redefs [util/roll-dice (constantly [5 5])]
    (let [bailed (util/apply-jail-spell (jailed-game) :jail/bail)
          rolled (core/advance-board bailed)]
      (is (= 20 (get-in rolled [:players 0 :cell-residency])))
      (is (= "A" (turn-of rolled)))
      (is (contains? (offered rolled) :roll)))))

(defn- escaped-by-doubles? [tx]
  (and (= :bail (:type tx))
       (= [:roll :double] (take 2 (:means tx)))))

(defn- play
  "Plays 600 steps of a game, counting jail escapes by
  doubles, and rolls made later in those same turns."
  [seed]
  (rng/with-seed seed
    (loop [state   (core/init-game-state (repeat 3 {:function decide}))
           steps   0
           escaped false
           counts  {:escapes 0 :extra-rolls 0}]
      (if (or (= :complete (:status state)) (< 600 steps))
        counts
        (let [after   (core/advance-board state)
              txs     (drop (count (:transactions state)) (:transactions after))
              escape? (some escaped-by-doubles? txs)
              ;; Still in the turn that `state` was in. Ending a turn
              ;; empties the dice rolls
              same?   (and (= (turn-of state) (turn-of after))
                           (seq (get-in after [:current-turn :dice-rolls])))]
          (recur after
                 (inc steps)
                 (boolean (and same? (or escaped escape?)))
                 (cond-> counts
                   escape? (update :escapes inc)
                   (and escaped (some #(= :roll (:type %)) txs))
                   (update :extra-rolls inc))))))))

(deftest no-extra-rolls-over-many-turns
  (let [totals (apply merge-with + (pmap play (seeds 25)))]
    (is (pos? (:escapes totals)))
    (is (zero? (:extra-rolls totals)))))
