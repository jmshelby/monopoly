(ns jmshelby.monopoly.bankruptcy-test
  "Bankruptcies must settle once, and never leave a bankrupt
  player holding property."
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.core :as core]
            [jmshelby.monopoly.player :as player]
            [jmshelby.monopoly.property :as property]
            [jmshelby.monopoly.util :as util]
            [jmshelby.monopoly.test-seed :refer [seeded]]))

(use-fixtures :each seeded)

(defn- decide
  "Only `bidder` bids in auctions, always at the required bid.
  Mortgaged acquisitions pay just the interest."
  [bidder]
  (fn [_game-state player-id method params]
    (case method
      :take-turn      {:action :done}
      :auction-bid    (if (= bidder player-id)
                        {:action :bid :bid (:required-bid params)}
                        {:action :decline})
      :acquisition    (update-vals (:properties params) (constantly :pay-interest))
      {:action :decline})))

(defn- game [players bidder]
  (core/init-game-state (repeat players {:function (decide bidder)})))

(defn- bankruptcies [game-state]
  (->> (:transactions game-state)
       (filter #(= :bankruptcy (:type %)))
       (map (juxt :player :to))))

(defn- bankrupt-owners [game-state]
  (->> (:players game-state)
       (filter #(and (= :bankrupt (:status %)) (seq (:properties %))))
       (map :id)))

(def ^:private mortgaged {:status :mortgaged :house-count 0})

(deftest auction-winner-is-the-one-who-gets-it
  (testing "with a bankrupt player seated before the winner"
    (let [before (assoc-in (game 3 "B") [:players 0 :status] :bankrupt)
          after  (util/apply-auction-property-workflow before :boardwalk)
          tx     (last (:transactions after))]
      (is (= [:auction-completed "B"] ((juxt :type :winner) tx)))
      (is (= #{:boardwalk} (set (keys (get-in after [:players 1 :properties])))))
      (is (= (- 1500 (:winning-bid tx)) (get-in after [:players 1 :cash])))
      (is (= (get-in before [:players 0]) (get-in after [:players 0])))
      (is (= (get-in before [:players 2]) (get-in after [:players 2]))))))

(deftest creditor-who-cannot-pay-the-fees-goes-bankrupt-once
  (let [before (-> (game 4 "C")
                   (assoc-in [:players 0 :cash] 0)
                   (assoc-in [:players 0 :properties]
                             {:boardwalk mortgaged :park-place mortgaged :reading-railroad mortgaged})
                   (assoc-in [:players 1 :cash] 5))
        after  (#'player/bankrupt-to-player before
                                            (util/player-by-id before "A")
                                            (util/player-by-id before "B"))]
    (is (= [["A" "B"] ["B" :bank]] (bankruptcies after)))
    (is (empty? (bankrupt-owners after)))
    (testing "the bank auctions everything off"
      (is (= #{:boardwalk :park-place :reading-railroad}
             (set (keys (get-in after [:players 2 :properties]))))))))

(deftest creditor-gets-the-house-money-not-the-houses
  (let [before (-> (game 3 nil)
                   (assoc-in [:players 0 :cash] 10)
                   (assoc-in [:players 0 :properties]
                             {:boardwalk  {:status :paid :house-count 2}
                              :park-place {:status :paid :house-count 2}}))
        after  (#'player/bankrupt-to-player before
                                            (util/player-by-id before "A")
                                            (util/player-by-id before "B"))]
    (testing "4 houses sell back at $100 each, and go to the creditor with the cash on hand"
      (is (= [0 1910 1500] (map :cash (:players after)))))
    (is (= {:boardwalk  {:status :paid :house-count 0}
            :park-place {:status :paid :house-count 0}}
           (get-in after [:players 1 :properties])))
    (testing "the transaction still records what the debtor held"
      (let [tx (first (filter #(= :bankruptcy (:type %)) (:transactions after)))]
        (is (= [10 400] ((juxt :cash :cash-from-assets) tx)))
        (is (= 2 (get-in tx [:properties :boardwalk :house-count])))))))

(deftest trade-that-bankrupts-the-receiver
  (testing "properties not yet handed over stay with the solvent giver"
    (let [before (-> (game 3 "C")
                     (assoc-in [:players 0 :properties]
                               {:boardwalk mortgaged :park-place mortgaged})
                     (assoc-in [:players 1 :cash] 5))
          after  (property/transfer before
                                    (util/player-by-id before "A")
                                    (util/player-by-id before "B")
                                    [:boardwalk :park-place])]
      (is (= [["B" :bank]] (bankruptcies after)))
      (is (empty? (bankrupt-owners after)))
      (is (= 1 (count (get-in after [:players 0 :properties]))))
      (is (= 1 (count (get-in after [:players 2 :properties])))))))

(deftest full-games-settle-each-bankruptcy-once
  (testing "seed that used to bankrupt player A eight times"
    (let [end (core/rand-game-end-state 4 2000 {:seed 4274963538})
          ids (map first (bankruptcies end))]
      (is (nil? (:exception end)))
      (is (seq ids))
      (is (= (distinct ids) ids))
      (is (empty? (bankrupt-owners end))))))
