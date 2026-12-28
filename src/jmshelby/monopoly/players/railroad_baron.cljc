(ns jmshelby.monopoly.players.railroad-baron
  "Railroad Baron player profile (unproven strategy).

  Bets on steady income instead of big builds: it chases
  railroads and utilities hard (paying well over face in
  auctions, and trading streets away to collect them), sits
  on a large cash pile, and only builds on the cheap groups.
  The open question: can steady rent plus a fat cushion beat
  players who go all in on houses?"
  (:require [jmshelby.monopoly.util :as util]
            [jmshelby.monopoly.players.common :as common]))

(def transit? #{:railroad :utility})

(def cash-pile
  "Cash it likes to keep, outside of railroads and utilities"
  200)

(def cheap-house-price
  "Only builds on groups with houses at or below this price"
  150)

(def offer-steps
  "Multiples of face value it offers for a railroad or utility"
  [1.2 1.5 1.7])

(defn- transit-prop? [game-state prop-name]
  (transit? (:type (common/prop-def game-state prop-name))))

(defn- spare-streets
  "Our streets with no houses that aren't part of a monopoly,
  and wouldn't hand the other player one"
  [game-state player-id to-id]
  (->> (common/my-props game-state player-id)
       (filter #(= :street (-> % :def :type)))
       (remove :group-monopoly?)
       (filter #(zero? (:house-count %)))
       (remove #(common/completes-group? game-state to-id (-> % :def :name)))
       (sort-by #(-> % :def :price))))

(defn proposal
  "Offer streets (then cash) for someone else's railroad or utility"
  [game-state player-id cash]
  (->> (common/opponents game-state player-id)
       (mapcat (fn [opp]
                 (let [spare (delay (spare-streets game-state player-id (:id opp)))]
                   (->> (:properties opp)
                        (filter (fn [[prop-name state]]
                                  (and (transit-prop? game-state prop-name)
                                       (zero? (:house-count state 0)))))
                        (map (fn [[prop-name _]] [opp spare prop-name]))))))
       (mapcat (fn [[opp spare prop-name]]
                 (let [price (:price (common/prop-def game-state prop-name))]
                   (for [step offer-steps
                         :let [goal   (* step price)
                               props  (reduce (fn [acc p]
                                                (if (< (reduce + 0 (map #(-> % :def :price) acc)) goal)
                                                  (conj acc p)
                                                  (reduced acc)))
                                              []
                                              @spare)
                               pvalue (reduce + 0 (map #(-> % :def :price) props))
                               need   (max 0 (int (- goal pvalue)))
                               spend  (max 0 (- cash cash-pile))]
                         :when (<= need spend)
                         :when (or (seq props) (pos? need))]
                     {:trade/to-player (:id opp)
                      :trade/asking    {:properties #{prop-name}}
                      :trade/offering  (cond-> {}
                                         (seq props) (assoc :properties (set (map #(-> % :def :name) props)))
                                         (pos? need) (assoc :cash need))}))))
       (common/new-offers game-state player-id)
       first))

(defn- take-turn
  [game-state player-id cash actions]
  (let [build      (when (:buy-house actions)
                     (->> (common/house-options game-state player-id)
                          (filter #(<= (:price %) cheap-house-price))
                          (filter #(< (:house-count %) 3))
                          (filter #(<= (+ (:price %) cash-pile) cash))
                          (sort-by :price)
                          first))
        unmortgage (when (:unmortgage-property actions)
                     (->> (common/my-props game-state player-id)
                          (filter #(= :mortgaged (:status %)))
                          (filter #(<= (+ (common/unmortgage-cost (:def %)) 200) cash))
                          ;; Income makers first
                          (sort-by #(if (transit? (-> % :def :type)) 0 1))
                          first))
        offer      (when (and (:trade-proposal actions)
                              (not (:roll actions)))
                     (proposal game-state player-id cash))]
    (cond
      (:roll actions)           {:action :roll}
      (:jail/bail-card actions) {:action :jail/bail-card}
      (and (:jail/bail actions)
           (<= (+ 50 cash-pile) cash)) {:action :jail/bail}
      (:jail/roll actions)      {:action :jail/roll}
      offer                     (assoc offer :action :trade-proposal)
      unmortgage                {:action :unmortgage-property
                                 :property-name (-> unmortgage :def :name)}
      build                     {:action :buy-house :property-name (:name build)}
      :else                     {:action :done})))

(defn decide
  [game-state player-id method params]
  (let [{cash :cash} (util/player-by-id game-state player-id)]
    (case method

      :take-turn
      (take-turn game-state player-id cash (:actions-available params))

      :property-option
      (let [{prop-type :type
             price     :price
             prop-name :name} (:property params)]
        {:action (if (or (transit? prop-type)
                         (common/completes-group? game-state player-id prop-name)
                         (<= (+ price cash-pile) cash))
                   :buy
                   :decline)})

      :auction-bid
      (let [{:keys [property required-bid]} params
            limit (case (:type property)
                    :railroad (min (* 2 (:price property)) (- cash 50))
                    :utility  (min (* 1.5 (:price property)) (- cash 50))
                    (min (* 0.8 (:price property)) (- cash cash-pile)))]
        (if (<= required-bid limit)
          {:action :bid :bid required-bid}
          {:action :decline}))

      ;; Never gives up a railroad or utility; otherwise wants a good deal
      :trade-proposal
      {:action (if (and (not-any? #(transit-prop? game-state %)
                                  (get-in params [:trade/asking :properties]))
                        (not (common/gives-monopoly? game-state params))
                        (<= 1.3 (common/face-ratio game-state params)))
                 :accept
                 :decline)}

      ;; Streets go first, railroads and utilities last
      :raise-funds
      (common/raise-funds game-state player-id
                          :order :mortgage-first
                          :mortgage-key (juxt #(if (transit? (-> % :def :type)) 1 0)
                                              #(-> % :def :mortgage)))

      :acquisition
      (->> (:properties params)
           (map (fn [[prop-name {:keys [unmortgage-cost type]}]]
                  [prop-name (if (or (and (transit? type) (<= unmortgage-cost cash))
                                     (<= (+ unmortgage-cost cash-pile) cash))
                               :pay-mortgage
                               :pay-interest)]))
           (into {})))))
