(ns jmshelby.monopoly.players.impulsive-test
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.players.common :as common]
            [jmshelby.monopoly.players.impulsive :as impulsive]
            [jmshelby.monopoly.players.test-helpers :refer [game]]
            [jmshelby.monopoly.test-seed :refer [seeded]]))

(use-fixtures :each seeded)

(deftest always-buys
  (let [gs (game :impulsive :cash {0 401})]
    (is (= :buy (:action (impulsive/decide gs "A" :property-option {:property (common/prop-def gs :boardwalk)}))))))

(deftest auction-bids-stay-valid
  (testing "never bids more than it has, or below the required bid"
    (let [gs (game :impulsive :cash {0 250})
          bw (common/prop-def gs :boardwalk)]
      (dotimes [_ 50]
        (let [{:keys [action bid]} (impulsive/decide gs "A" :auction-bid {:property bw :required-bid 260 :highest-bid 250})]
          (is (= :decline action))
          (is (nil? bid))))
      (dotimes [_ 50]
        (let [{:keys [action bid]} (impulsive/decide gs "A" :auction-bid {:property bw :required-bid 200 :highest-bid 190})]
          (is (#{:bid :decline} action))
          (when (= :bid action) (is (= 200 bid))))))))

(deftest take-turn
  (let [gs (game :impulsive)]
    (is (= :jail/bail (:action (impulsive/decide gs "A" :take-turn {:actions-available #{:done :jail/roll :jail/bail}}))))
    (is (= :roll (:action (impulsive/decide gs "A" :take-turn {:actions-available #{:done :roll :trade-proposal}}))))))

(deftest random-trades-are-valid
  (testing "any offer it makes asks for a tradeable property and offers cash it has"
    (let [gs (game :impulsive :cash {0 300} :owners {1 {:boardwalk 0 :park-place 2}})]
      (dotimes [_ 200]
        (let [d (impulsive/decide gs "A" :take-turn {:actions-available #{:done :trade-proposal}})]
          (when (= :trade-proposal (:action d))
            (is (= "B" (:trade/to-player d)))
            (is (= #{:boardwalk} (get-in d [:trade/asking :properties])))
            (is (<= 1 (get-in d [:trade/offering :cash]) 300))))))))
