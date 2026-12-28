(ns jmshelby.monopoly.players.common
  "Shared helpers for player profiles (decide functions).
  Everything here is read-only over the game state: helpers
  look things up or compute values, and never change state."
  (:require [jmshelby.monopoly.util :as util]))

;; ======= Lookups =============================

(defn prop-def
  "Board definition for a property name"
  [game-state prop-name]
  ((util/board-prop->def (:board game-state)) prop-name))

(defn my-props
  "Owned property details (see util/owned-property-details)
  for just the given player, as a seq."
  [game-state player-id]
  (->> (util/owned-property-details game-state)
       vals
       (filter #(= player-id (:owner %)))))

(defn owner-of
  "Player id that owns the given property, or nil"
  [game-state prop-name]
  (:owner ((util/owned-property-details game-state) prop-name)))

(defn group-members
  "Set of property names in a street group"
  [game-state group-name]
  (->> game-state :board :properties
       (filter #(= group-name (:group-name %)))
       (map :name)
       set))

(defn unmortgage-cost
  "Cost to lift a mortgage (110%, rounded up). Delegates to the
  engine's util/unmortgage-cost so the two can't drift apart."
  [pdef]
  (util/unmortgage-cost (:mortgage pdef)))

(defn opponents
  "Other players still in the game"
  [game-state player-id]
  (->> game-state :players
       (remove #(= player-id (:id %)))
       (filter #(= :playing (:status %)))))

(defn percent-props-owned
  "Fraction of all board properties that have an owner"
  [game-state]
  (/ (count (util/owned-properties game-state))
     (count (->> game-state :board :properties))))

;; ======= Board knowledge =====================

(def landing-weight
  "Approximate long-run chance (in percent) of ending a move on
  each property, on the standard board. Jail and the 'go to'
  cards make some cells (orange, red, railroads) busier than
  others. Unknown names fall back to an average of 2.5."
  {:mediterranean-ave     2.1
   :baltic-ave            2.2
   :reading-railroad      2.9
   :oriental-ave          2.3
   :vermont-ave           2.3
   :connecticut-ave       2.3
   :st-charles-place      2.7
   :electric-company      2.6
   :states-ave            2.4
   :virginia-ave          2.4
   :pennsylvania-railroad 2.9
   :st-james-place        2.8
   :tennessee-ave         2.9
   :new-york-ave          3.1
   :kentucky-ave          2.8
   :indiana-ave           2.7
   :illinois-ave          3.2
   :b&o-railroad          3.1
   :atlantic-ave          2.7
   :ventnor-ave           2.7
   :water-works           2.8
   :marvin-gardens        2.6
   :pacific-ave           2.7
   :north-carolina-ave    2.6
   :pennsylvania-ave      2.5
   :short-line-railroad   2.4
   :park-place            2.2
   :boardwalk             2.6})

(defn weight
  "Landing weight for a property name"
  [prop-name]
  (get landing-weight prop-name 2.5))

;; ======= Monopoly awareness ==================

(defn completes-group?
  "Would the given player have the whole street group,
  if they also owned this property?"
  [game-state player-id prop-name]
  (let [pdef (prop-def game-state prop-name)]
    (and (= :street (:type pdef))
         (let [others (disj (group-members game-state (:group-name pdef))
                            prop-name)]
           (every? #(= player-id (owner-of game-state %)) others)))))

(defn blocks-group?
  "Does this property stand between some *other* player
  and a street monopoly? (They own the rest of the group.)"
  [game-state player-id prop-name]
  (let [pdef (prop-def game-state prop-name)]
    (and (= :street (:type pdef))
         (let [others (disj (group-members game-state (:group-name pdef))
                            prop-name)
               owners (set (map #(owner-of game-state %) others))]
           (and (= 1 (count owners))
                (let [o (first owners)]
                  (and o (not= o player-id))))))))

(defn group-owned-by
  "How many of this property's group the player owns"
  [game-state player-id prop-name]
  (let [pdef (prop-def game-state prop-name)]
    (if (= :street (:type pdef))
      (->> (group-members game-state (:group-name pdef))
           (filter #(= player-id (owner-of game-state %)))
           count)
      0)))

(defn type-owned-by
  "How many properties of this type (railroad, utility..) the player owns"
  [game-state player-id prop-type]
  (->> (my-props game-state player-id)
       (filter #(= prop-type (-> % :def :type)))
       count))

(defn max-opponent-rent
  "Worst single rent any opponent could charge us right now.
  Utilities use an average roll of 7."
  [game-state player-id]
  (let [owned (util/owned-property-details game-state)]
    (->> owned
         (remove (fn [[_ d]] (= player-id (:owner d))))
         (filter (fn [[_ d]] (= :paid (:status d))))
         (map (fn [[prop-name _]]
                (util/calculate-rent prop-name owned [3 4])))
         (reduce max 0))))

(defn opponents-have-houses?
  [game-state player-id]
  (->> (opponents game-state player-id)
       (mapcat (comp vals :properties))
       (some #(pos? (:house-count % 0)))
       boolean))

;; ======= Building ============================

(defn house-options
  "Houses the player could add right now under the even-building
  and inventory rules, ignoring whether they can afford them.
  Seq of maps: {:group :name :price :house-count}."
  [game-state player-id]
  (let [props (my-props game-state player-id)
        by-name (into {} (map (juxt #(-> % :def :name) identity) props))]
    (->> (util/potential-house-purchases props)
         (map (fn [[group prop-name price]]
                {:group       group
                 :name        prop-name
                 :price       price
                 :house-count (:house-count (by-name prop-name))}))
         ;; Inventory check reads the current player, which
         ;; is always us during :take-turn
         (filter #(util/can-build-house-inventory? game-state (:name %))))))

(defn house-gain
  "Extra rent per turn (rent jump x landing weight) for each
  dollar spent, if one house were added to this property."
  [game-state {:keys [name house-count price]}]
  (let [pdef     (prop-def game-state name)
        rent-now (if (zero? house-count)
                   (:group-rent pdef)
                   (nth (:house-rent pdef) (dec house-count)))
        rent-new (nth (:house-rent pdef) house-count)]
    (/ (* (- rent-new rent-now) (weight name))
       price)))

;; ======= Raising funds =======================

(defn raise-funds
  "Choose one sell-house or mortgage action that is valid right now.
  Never throws while the player still has something to liquidate.

  Options:
    :order        - :mortgage-first (default) or :houses-first
    :mortgage-key - sort key fn over owned details, lowest is
                    mortgaged first (default: lowest mortgage value)
    :house-key    - sort key fn over owned details, lowest sells
                    a house first (default: cheapest house price)"
  [game-state player-id & {:keys [order mortgage-key house-key]
                           :or   {order        :mortgage-first
                                  mortgage-key #(-> % :def :mortgage)
                                  house-key    #(-> % :def :house-price)}}]
  (let [player    (util/player-by-id game-state player-id)
        props     (my-props game-state player-id)
        sellable  (->> props
                       (filter #(pos? (:house-count %)))
                       (filter #(first (util/can-sell-house?
                                        game-state player
                                        (-> % :def :name))))
                       (sort-by house-key))
        ;; Prefer properties in groups with no buildings at all,
        ;; then fall back to any bare property
        group-houses (fn [p]
                       (if-let [g (-> p :def :group-name)]
                         (->> props
                              (filter #(= g (-> % :def :group-name)))
                              (map :house-count)
                              (reduce + 0))
                         0))
        bare      (->> props
                       (filter #(= :paid (:status %)))
                       (filter #(zero? (:house-count %))))
        mortgages (concat (->> bare (filter #(zero? (group-houses %))) (sort-by mortgage-key))
                          (->> bare (remove #(zero? (group-houses %))) (sort-by mortgage-key)))
        sell      (when-let [p (first sellable)]
                    {:action        :sell-house
                     :property-name (-> p :def :name)})
        mortgage  (when-let [p (first mortgages)]
                    {:action        :mortgage-property
                     :property-name (-> p :def :name)})]
    (or (if (= order :houses-first)
          (or sell mortgage)
          (or mortgage sell))
        (throw (ex-info "Player cannot raise funds - no assets to liquidate"
                        {:player-id player-id})))))

;; ======= Trades ==============================

(defn resources-value
  "Face value of one side of a trade, from the giving player's
  point of view. Mortgaged properties count at their mortgage
  value, and cards at $50 each."
  [game-state giver-id resources]
  (let [giver (util/player-by-id game-state giver-id)]
    (->> resources
         (mapcat (fn [[kind v]]
                   (case kind
                     :cash       [v]
                     :cards      (repeat (count v) 50)
                     :properties (map (fn [prop-name]
                                        (let [pdef (prop-def game-state prop-name)]
                                          (if (= :mortgaged (get-in giver [:properties prop-name :status]))
                                            (:mortgage pdef)
                                            (:price pdef))))
                                      v)
                     [0])))
         (reduce + 0))))

(defn face-ratio
  "Offered value over asked value, for a proposal sent to us"
  [game-state proposal]
  (let [ask   (resources-value game-state (:trade/to-player proposal)
                               (:trade/asking proposal))
        offer (resources-value game-state (:trade/from-player proposal)
                               (:trade/offering proposal))]
    (if (pos? ask) (/ offer ask) 100)))

(defn gives-monopoly?
  "Would the proposer complete a street group by taking any of the
  properties they are asking us for?"
  [game-state proposal]
  (let [from (:trade/from-player proposal)]
    (->> (get-in proposal [:trade/asking :properties])
         (some #(completes-group? game-state from %))
         boolean)))

(defn- offers-made
  "Every offer the player has made in this game, as [to asking offering].
  (Read from the transactions the engine logs for proposals.)"
  [game-state player-id]
  (into #{}
        (comp (filter #(and (= :trade (:type %))
                            (= :proposal (:status %))
                            (= player-id (:from %))))
              (map (juxt :to :asking :offering)))
        (:transactions game-state)))

(defn new-offers
  "Of these offers, the ones the player hasn't made before in this
  game. Goes through the game's transactions only once, however many
  offers there are."
  [game-state player-id offers]
  (let [made (delay (offers-made game-state player-id))]
    (remove #(contains? @made ((juxt :trade/to-player :trade/asking :trade/offering) %))
            offers)))

(defn already-proposed?
  "Has this exact offer been made before in this game?"
  [game-state player-id offer]
  (empty? (new-offers game-state player-id [offer])))

(defn tradeable?
  "Can this property be traded right now? (The engine only
  allows trading properties that have no houses.)"
  [game-state prop-name]
  (let [d ((util/owned-property-details game-state) prop-name)]
    (and d (zero? (:house-count d)))))
