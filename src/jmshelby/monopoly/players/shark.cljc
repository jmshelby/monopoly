(ns jmshelby.monopoly.players.shark
  "Shark player profile (strong / hard).

  Thinks in monopolies. It values each property by what it
  does for street groups (completing ours, or blocking someone
  else's), works trades to finish its own groups, refuses
  trades that hand an opponent one, builds quickly to three
  houses where the rent jump per dollar is best, and keeps a
  cash reserve sized to the worst rent it could be hit with."
  (:require [jmshelby.monopoly.util :as util]
            [jmshelby.monopoly.players.common :as common]))

;; ======= Tunables ============================

(def target-houses
  "Builds every monopoly up to this many houses before going higher"
  3)

(def offer-steps
  "Trade offers for the same property escalate through these
  multiples of the asked property's face value"
  [1.1 1.3 1.5 1.8])

(def accept-margin
  "Wants at least this much more value than it gives up"
  1.1)

;; ======= Valuation ===========================

(defn reserve
  "Cash to keep on hand: half the worst rent we could be charged,
  kept between $75 and $400"
  [game-state player-id]
  (-> (common/max-opponent-rent game-state player-id)
      (/ 2) (max 75) (min 400)))

(defn prop-value
  "What a property is worth to this player, in dollars"
  [game-state player-id prop-name]
  (let [pdef  (common/prop-def game-state prop-name)
        price (:price pdef)]
    (case (:type pdef)
      :street
      (cond
        (common/completes-group? game-state player-id prop-name) (* 2.0 price)
        (common/blocks-group? game-state player-id prop-name)    (* 1.5 price)
        (pos? (common/group-owned-by game-state player-id prop-name)) (* 1.2 price)
        :else price)
      :railroad
      (* price (+ 1 (* 0.15 (common/type-owned-by game-state player-id :railroad))))
      :utility
      (* price (if (pos? (common/type-owned-by game-state player-id :utility)) 1.0 0.8))
      price)))

(defn- monopoly-groups
  "Group names the player has a monopoly in"
  [game-state player-id]
  (->> (common/my-props game-state player-id)
       (filter :group-monopoly?)
       (map #(-> % :def :group-name))
       set))

(defn- junk?
  "A property we'd happily trade or mortgage: not part of one of
  our monopolies, and not one step away from completing a group"
  [game-state player-id monopolies prop]
  (let [pdef (:def prop)]
    (case (:type pdef)
      :street  (and (not (monopolies (:group-name pdef)))
                    (< (common/group-owned-by game-state player-id (:name pdef))
                       (dec (count (common/group-members game-state (:group-name pdef))))))
      :utility true
      false)))

;; ======= Trades: proposing ===================

(defn- trade-targets
  "Properties that would finish one of our groups, owned by a
  single opponent who could trade them to us right now"
  [game-state player-id]
  (->> (common/my-props game-state player-id)
       (filter #(= :street (-> % :def :type)))
       (remove :group-monopoly?)
       (map #(-> % :def :group-name))
       distinct
       (keep (fn [group]
               (let [missing (->> (common/group-members game-state group)
                                  (remove #(= player-id (common/owner-of game-state %))))
                     owners  (set (map #(common/owner-of game-state %) missing))]
                 (when (and (= 1 (count owners))
                            (first owners)
                            (every? #(common/tradeable? game-state %) missing))
                   {:group   group
                    :owner   (first owners)
                    :missing (set missing)}))))))

(defn- build-offer
  "Assemble an offer worth `goal` face dollars, from junk
  properties first and then cash, never paying out below reserve"
  [game-state player-id cash to-id goal]
  (let [monopolies (monopoly-groups game-state player-id)
        spare      (->> (common/my-props game-state player-id)
                        (filter #(junk? game-state player-id monopolies %))
                        (filter #(zero? (:house-count %)))
                        ;; Don't hand the other side a monopoly
                        (remove #(common/completes-group? game-state to-id (-> % :def :name)))
                        (sort-by #(-> % :def :price)))
        face       (fn [p] (if (= :mortgaged (:status p))
                             (-> p :def :mortgage)
                             (-> p :def :price)))
        props      (reduce (fn [acc p]
                             (if (< (reduce + 0 (map face acc)) goal)
                               (conj acc p)
                               (reduced acc)))
                           [] spare)
        prop-value (reduce + 0 (map face props))
        cash-need  (max 0 (int (- goal prop-value)))
        spendable  (max 0 (- cash (reserve game-state player-id) 150))]
    (when (<= cash-need spendable)
      (cond-> {}
        (seq props)     (assoc :properties (set (map #(-> % :def :name) props)))
        (pos? cash-need) (assoc :cash cash-need)))))

(defn proposal
  "Best trade offer to make right now, or nil"
  [game-state player-id cash]
  (->> (trade-targets game-state player-id)
       (mapcat (fn [{:keys [owner missing]}]
                 (let [ask-face (->> missing
                                     (map #(:price (common/prop-def game-state %)))
                                     (reduce +))]
                   (for [step offer-steps
                         :let [offering (build-offer game-state player-id cash owner
                                                     (* step ask-face))]
                         :when (seq offering)]
                     {:trade/to-player owner
                      :trade/asking    {:properties missing}
                      :trade/offering  offering}))))
       (common/new-offers game-state player-id)
       first))

;; ======= Trades: answering ===================

(defn- side-value
  "Value of trade resources from our point of view"
  [game-state player-id resources]
  (->> resources
       (mapcat (fn [[kind v]]
                 (case kind
                   :cash       [v]
                   :cards      (repeat (count v) 50)
                   :properties (map #(prop-value game-state player-id %) v)
                   [0])))
       (reduce + 0)))

(defn accept-trade?
  [game-state player-id proposal]
  (let [gain       (side-value game-state player-id (:trade/offering proposal))
        loss       (side-value game-state player-id (:trade/asking proposal))
        they-win   (common/gives-monopoly? game-state proposal)
        we-win     (->> (get-in proposal [:trade/offering :properties])
                        (some #(common/completes-group? game-state player-id %)))]
    (and (or (not they-win) we-win)
         (>= gain (* accept-margin loss)))))

;; ======= Turn ================================

(defn- after-rolling
  "What to do on our turn when we can't roll"
  [game-state player-id cash actions]
  (let [reserve-amt (reserve game-state player-id)
        monopolies  (monopoly-groups game-state player-id)
        options     (when (or (:buy-house actions) (:mortgage-property actions))
                      (common/house-options game-state player-id))
        ;; Best value house, filling every group to the target first
        best-house  (fn [opts]
                      (->> opts
                           (sort-by #(- (common/house-gain game-state %)))
                           first))
        under       (filter #(< (:house-count %) target-houses) options)
        want        (best-house (if (seq under) under options))
        build       (when (and (:buy-house actions)
                               want
                               (<= (+ (:price want) reserve-amt) cash)
                               ;; Past the target, keep a bigger cushion
                               (or (< (:house-count want) target-houses)
                                   (<= (+ (:price want) (* 2 reserve-amt)) cash)))
                      want)
        ;; Short on cash for a house we really want? Mortgage junk to pay for it
        fund        (when (and (not build)
                               (:mortgage-property actions)
                               (seq under))
                      (->> (common/my-props game-state player-id)
                           (filter #(= :paid (:status %)))
                           (filter #(zero? (:house-count %)))
                           (filter #(junk? game-state player-id monopolies %))
                           (sort-by #(prop-value game-state player-id (-> % :def :name)))
                           first))
        unmortgage  (when (and (:unmortgage-property actions)
                               (empty? under))
                      (->> (common/my-props game-state player-id)
                           (filter #(= :mortgaged (:status %)))
                           (filter #(<= (+ (common/unmortgage-cost (:def %)) reserve-amt 100) cash))
                           ;; Monopoly groups first, then by value
                           (sort-by (juxt #(if (monopolies (-> % :def :group-name)) 0 1)
                                          #(- (prop-value game-state player-id (-> % :def :name)))))
                           first))
        offer       (when (:trade-proposal actions)
                      (proposal game-state player-id cash))
        ;; Early on, get out and buy; once opponents have built, jail is a safe place
        leave-jail? (and (< (common/percent-props-owned game-state) 0.75)
                         (not (common/opponents-have-houses? game-state player-id)))]
    (cond
      (and leave-jail? (:jail/bail-card actions)) {:action :jail/bail-card}
      (and leave-jail? (:jail/bail actions)
           (<= (+ 50 reserve-amt) cash))          {:action :jail/bail}
      (:jail/roll actions)                        {:action :jail/roll}
      (:jail/bail-card actions)                   {:action :jail/bail-card}
      offer                                       (assoc offer :action :trade-proposal)
      build                                       {:action :buy-house :property-name (:name build)}
      fund                                        {:action :mortgage-property
                                                   :property-name (-> fund :def :name)}
      unmortgage                                  {:action :unmortgage-property
                                                   :property-name (-> unmortgage :def :name)}
      :else                                       {:action :done})))

(defn- take-turn
  [game-state player-id cash actions]
  ;; Rolling always comes first, so there's nothing to think about
  (if (:roll actions)
    {:action :roll}
    (after-rolling game-state player-id cash actions)))

(defn decide
  [game-state player-id method params]
  (let [{cash :cash} (util/player-by-id game-state player-id)]
    (case method

      :take-turn
      (take-turn game-state player-id cash (:actions-available params))

      ;; Buy unless it leaves us thin, but always grab monopoly makers/blockers
      :property-option
      (let [prop-name (-> params :property :name)
            price     (-> params :property :price)
            key-prop? (or (common/completes-group? game-state player-id prop-name)
                          (common/blocks-group? game-state player-id prop-name))]
        {:action (if (or key-prop?
                         (<= (+ price (reserve game-state player-id)) cash))
                   :buy
                   :decline)})

      ;; Bid up to what it's worth to us
      :auction-bid
      (let [{:keys [property required-bid]} params
            prop-name (:name property)
            key-prop? (or (common/completes-group? game-state player-id prop-name)
                          (common/blocks-group? game-state player-id prop-name))
            limit     (min (prop-value game-state player-id prop-name)
                           (if key-prop?
                             cash
                             (- cash (reserve game-state player-id))))]
        (if (and (<= required-bid limit) (<= required-bid cash))
          {:action :bid :bid required-bid}
          {:action :decline}))

      :trade-proposal
      {:action (if (accept-trade? game-state player-id params) :accept :decline)}

      ;; Mortgage the least useful land first, sell houses last
      ;; (cheapest group first, they earn the least)
      :raise-funds
      (common/raise-funds game-state player-id
                          :order :mortgage-first
                          :mortgage-key #(prop-value game-state player-id (-> % :def :name)))

      ;; Lift the mortgage on anything that finishes a group, if affordable
      :acquisition
      (let [reserve-amt (reserve game-state player-id)]
        (->> (:properties params)
             (map (fn [[prop-name {:keys [unmortgage-cost]}]]
                    [prop-name (if (or (and (common/completes-group? game-state player-id prop-name)
                                            (<= unmortgage-cost cash))
                                       (<= (+ unmortgage-cost reserve-amt 200) cash))
                                 :pay-mortgage
                                 :pay-interest)]))
             (into {}))))))
