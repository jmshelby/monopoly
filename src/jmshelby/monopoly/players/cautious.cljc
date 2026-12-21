(ns jmshelby.monopoly.players.cautious
  "Cautious player profile (easy).

  Plays scared: keeps a big cash cushion, buys and builds
  only when it can easily afford to, never starts a trade,
  and only accepts trades that are clearly in its favor."
  (:require [jmshelby.monopoly.util :as util]
            [jmshelby.monopoly.players.common :as common]))

(def cushion
  "Cash it wants left over after spending, by kind of spend"
  {:buy        300
   :auction    300
   :build      400
   :unmortgage 500
   :acquire    300})

(def auction-max-ratio
  "Never bids more than this fraction of face price"
  0.9)

(def trade-min-ratio
  "Accepts a trade only when offered face value is at least
  this many times what is asked for (more, if the trade
  would hand the other player a monopoly)"
  {:plain    1.5
   :monopoly 2.5})

(defn- take-turn
  [game-state player-id cash actions]
  (let [build      (when (:buy-house actions)
                     (->> (common/house-options game-state player-id)
                          (sort-by :price)
                          (filter #(<= (+ (:price %) (:build cushion)) cash))
                          first))
        unmortgage (when (:unmortgage-property actions)
                     (->> (common/my-props game-state player-id)
                          (filter #(= :mortgaged (:status %)))
                          (map :def)
                          (filter #(<= (+ (common/unmortgage-cost %) (:unmortgage cushion)) cash))
                          (sort-by common/unmortgage-cost)
                          first))]
    (cond
      (:roll actions)           {:action :roll}
      ;; Wants out of jail as soon as possible
      (:jail/bail-card actions) {:action :jail/bail-card}
      (:jail/bail actions)      {:action :jail/bail}
      (:jail/roll actions)      {:action :jail/roll}
      build                     {:action :buy-house :property-name (:name build)}
      unmortgage                {:action :unmortgage-property :property-name (:name unmortgage)}
      :else                     {:action :done})))

(defn decide
  [game-state player-id method params]
  (let [{cash :cash} (util/player-by-id game-state player-id)]
    (case method

      :take-turn
      (take-turn game-state player-id cash (:actions-available params))

      ;; Only buy with plenty left over
      :property-option
      {:action (if (<= (+ (-> params :property :price) (:buy cushion)) cash)
                 :buy
                 :decline)}

      ;; Bargain hunting only
      :auction-bid
      (let [{:keys [property required-bid]} params]
        (if (and (<= required-bid (* auction-max-ratio (:price property)))
                 (<= (+ required-bid (:auction cushion)) cash))
          {:action :bid :bid required-bid}
          {:action :decline}))

      ;; Lopsided offers only, and a very lopsided one to hand over a monopoly
      :trade-proposal
      {:action (if (<= (trade-min-ratio (if (common/gives-monopoly? game-state params)
                                          :monopoly
                                          :plain))
                       (common/face-ratio game-state params))
                 :accept
                 :decline)}

      ;; Houses are its safety net, so mortgage land first
      :raise-funds
      (common/raise-funds game-state player-id :order :mortgage-first)

      :acquisition
      (->> (:properties params)
           (map (fn [[prop-name {:keys [unmortgage-cost]}]]
                  [prop-name (if (<= (+ unmortgage-cost (:acquire cushion)) cash)
                               :pay-mortgage
                               :pay-interest)]))
           (into {})))))
