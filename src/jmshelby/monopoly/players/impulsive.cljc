(ns jmshelby.monopoly.players.impulsive
  "Impulsive player profile (easy, a bit chaotic).

  Buys everything it lands on, gets carried away in auctions,
  builds the moment it can, and now and then fires off a
  random trade offer. Its decisions use randomness, so the
  same position won't always get the same answer."
  (:require [jmshelby.monopoly.rng :as rng]
            [jmshelby.monopoly.util :as util]
            [jmshelby.monopoly.players.common :as common]))

(def trade-chance
  "Chance, each time it is asked what to do on its turn,
  that it tries a random trade offer"
  0.1)

(defn- rand-between [lo hi]
  (+ lo (rng/rand (- hi lo))))

(defn- random-offer
  "Pick some opponent's tradeable property and offer a random
  amount of cash for it (anywhere from a lowball to an overpay)."
  [game-state player-id cash]
  (let [targets (->> (common/opponents game-state player-id)
                     (mapcat (fn [p] (map (fn [[prop-name state]] [p prop-name state])
                                          (:properties p))))
                     (filter (fn [[_ _ state]] (zero? (:house-count state 0)))))]
    (when (seq targets)
      (let [[owner prop-name] (rng/rand-nth targets)
            price (:price (common/prop-def game-state prop-name))
            amount (-> (rand-between 0.5 1.2) (* price) int (min cash))]
        (when (pos? amount)
          (let [offer {:trade/to-player (:id owner)
                       :trade/asking    {:properties #{prop-name}}
                       :trade/offering  {:cash amount}}]
            (when-not (common/already-proposed? game-state player-id offer)
              offer)))))))

(defn- take-turn
  [game-state player-id cash actions]
  (let [offer      (when (and (:trade-proposal actions)
                              (not (:roll actions))
                              (< (rng/rand) trade-chance))
                     (random-offer game-state player-id cash))
        build      (when (:buy-house actions)
                     (->> (common/house-options game-state player-id)
                          (filter #(<= (:price %) cash))
                          seq))
        unmortgage (when (:unmortgage-property actions)
                     (->> (common/my-props game-state player-id)
                          (filter #(= :mortgaged (:status %)))
                          (map :def)
                          (filter #(<= (common/unmortgage-cost %) cash))
                          first))]
    (cond
      ;; Impatient, never sits in jail
      (:jail/bail-card actions) {:action :jail/bail-card}
      (:jail/bail actions)      {:action :jail/bail}
      (:jail/roll actions)      {:action :jail/roll}
      (:roll actions)           {:action :roll}
      offer                     (assoc offer :action :trade-proposal)
      ;; No cash reserve at all
      build                     {:action :buy-house :property-name (:name (rng/rand-nth build))}
      unmortgage                {:action :unmortgage-property :property-name (:name unmortgage)}
      :else                     {:action :done})))

(defn decide
  [game-state player-id method params]
  (let [{cash :cash} (util/player-by-id game-state player-id)]
    (case method

      :take-turn
      (take-turn game-state player-id cash (:actions-available params))

      ;; Always
      :property-option
      {:action :buy}

      ;; Makes up a new limit every time it is asked
      :auction-bid
      (let [{:keys [property required-bid]} params
            limit (* (rand-between 0.8 1.3) (:price property))]
        (if (and (<= required-bid limit)
                 (<= required-bid cash))
          {:action :bid :bid required-bid}
          {:action :decline}))

      ;; Weighted coin flip: the better the deal looks, the likelier a yes
      :trade-proposal
      (let [ratio (common/face-ratio game-state params)]
        {:action (if (< (rng/rand) (- ratio 0.5)) :accept :decline)})

      ;; Panics and sells houses first
      :raise-funds
      (common/raise-funds game-state player-id :order :houses-first)

      :acquisition
      (->> (:properties params)
           (map (fn [[prop-name {:keys [unmortgage-cost]}]]
                  [prop-name (if (<= unmortgage-cost cash)
                               :pay-mortgage
                               :pay-interest)]))
           (into {})))))
