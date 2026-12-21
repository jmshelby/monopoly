(ns jmshelby.monopoly.players.cautious-test
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.players.common :as common]
            [jmshelby.monopoly.players.cautious :as cautious]
            [jmshelby.monopoly.players.test-helpers :refer [game]]))

(defn- prop [gs name] (common/prop-def gs name))

(deftest property-option
  (testing "buys with a cushion left, declines without one"
    (let [rich (game :cautious :cash {0 1000})]
      (is (= :buy (:action (cautious/decide rich "A" :property-option {:property (prop rich :boardwalk)})))))
    (let [poor (game :cautious :cash {0 400})]
      (is (= :decline (:action (cautious/decide poor "A" :property-option {:property (prop poor :boardwalk)})))))))

(deftest auction-bid
  (let [gs (game :cautious :cash {0 1500})
        bw (prop gs :boardwalk)]
    (is (= {:action :bid :bid 300}
           (cautious/decide gs "A" :auction-bid {:property bw :required-bid 300 :highest-bid 290})))
    (is (= :decline
           (:action (cautious/decide gs "A" :auction-bid {:property bw :required-bid 400 :highest-bid 390})))
        "Never pays near face value")))

(deftest trade-proposal
  (let [gs (game :cautious :owners {0 {:mediterranean-ave 0 :oriental-ave 0}
                                    1 {:baltic-ave 0}})
        ask (fn [prop cash]
              {:trade/from-player "B"
               :trade/to-player   "A"
               :trade/asking      {:properties #{prop}}
               :trade/offering    {:cash cash}})]
    (is (= :accept (:action (cautious/decide gs "A" :trade-proposal (ask :oriental-ave 150)))))
    (is (= :decline (:action (cautious/decide gs "A" :trade-proposal (ask :oriental-ave 140)))))
    (testing "handing over a monopoly needs a much better deal"
      (is (= :decline (:action (cautious/decide gs "A" :trade-proposal (ask :mediterranean-ave 120)))))
      (is (= :accept (:action (cautious/decide gs "A" :trade-proposal (ask :mediterranean-ave 150))))))))

(deftest take-turn
  (let [gs (game :cautious)]
    (testing "gets out of jail as soon as it can"
      (is (= :jail/bail-card (:action (cautious/decide gs "A" :take-turn {:actions-available #{:done :jail/roll :jail/bail :jail/bail-card}}))))
      (is (= :jail/bail (:action (cautious/decide gs "A" :take-turn {:actions-available #{:done :jail/roll :jail/bail}})))))
    (testing "never proposes trades"
      (is (= :done (:action (cautious/decide gs "A" :take-turn {:actions-available #{:done :trade-proposal}}))))))
  (testing "builds only with plenty left over"
    (let [owners {0 {:mediterranean-ave 0 :baltic-ave 0}}]
      (is (= :buy-house (:action (cautious/decide (game :cautious :owners owners :cash {0 500})
                                                  "A" :take-turn {:actions-available #{:done :buy-house}}))))
      (is (= :done (:action (cautious/decide (game :cautious :owners owners :cash {0 400})
                                             "A" :take-turn {:actions-available #{:done :buy-house}})))))))
