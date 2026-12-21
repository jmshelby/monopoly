(ns jmshelby.monopoly.players.test-helpers
  "Small builders for player profile tests"
  (:require [jmshelby.monopoly.core :as core]))

(defn stub-player
  "A player fn with fixed, predictable answers: declines
  everything and ends its turn."
  [_game-state _player-id method _params]
  (case method
    :take-turn       {:action :done}
    :property-option {:action :decline}
    :auction-bid     {:action :decline}
    :trade-proposal  {:action :decline}
    :acquisition     {}))

(defn game
  "Two or more players. Seat A uses `profile`, everyone else is a
  stub. `owners` maps a seat index to {prop-name house-count-or-status}.
  `cash` maps a seat index to cash."
  [profile & {:keys [players owners cash]
              :or   {players 2 owners {} cash {}}}]
  (let [specs (into [profile] (repeat (dec players) {:profile :stub :function stub-player}))
        gs    (core/init-game-state specs)]
    (as-> gs *
      (reduce (fn [g [idx props]]
                (reduce (fn [g [prop v]]
                          (assoc-in g [:players idx :properties prop]
                                    (if (keyword? v)
                                      {:status v :house-count 0}
                                      {:status :paid :house-count v})))
                        g props))
              * owners)
      (reduce (fn [g [idx amount]] (assoc-in g [:players idx :cash] amount))
              * cash))))

(def no-actions #{:done})
