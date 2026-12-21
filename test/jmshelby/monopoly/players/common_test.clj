(ns jmshelby.monopoly.players.common-test
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.definitions :as defs]
            [jmshelby.monopoly.players.common :as common]
            [jmshelby.monopoly.players.test-helpers :refer [game]]))

(deftest landing-weight-matches-board
  (testing "every board property has a landing weight, and every key is a real property"
    (let [names (set (map :name (:properties defs/board)))]
      (is (= names (set (keys common/landing-weight)))))))

(deftest monopoly-awareness
  (let [gs (game :shark :owners {0 {:mediterranean-ave 0}
                                 1 {:oriental-ave 0 :vermont-ave 0}})]
    (testing "completes-group?"
      (is (common/completes-group? gs "A" :baltic-ave))
      (is (not (common/completes-group? gs "A" :connecticut-ave)))
      (is (common/completes-group? gs "B" :connecticut-ave))
      (is (not (common/completes-group? gs "A" :reading-railroad))))
    (testing "blocks-group?"
      (is (common/blocks-group? gs "A" :connecticut-ave))
      (is (not (common/blocks-group? gs "A" :baltic-ave)))
      (is (not (common/blocks-group? gs "B" :connecticut-ave))))))

(deftest raise-funds
  (testing "mortgage first, preferring groups with no houses"
    (let [gs (game :shark :owners {0 {:mediterranean-ave 1 :baltic-ave 1 :oriental-ave 0}})]
      (is (= {:action :mortgage-property :property-name :oriental-ave}
             (common/raise-funds gs "A")))))
  (testing "houses first when asked, and only where the even-building rule allows"
    (let [gs (game :shark :owners {0 {:mediterranean-ave 2 :baltic-ave 1 :oriental-ave 0}})]
      (is (= {:action :sell-house :property-name :mediterranean-ave}
             (common/raise-funds gs "A" :order :houses-first)))))
  (testing "falls back to selling houses when nothing is left to mortgage"
    (let [gs (game :shark :owners {0 {:mediterranean-ave 1 :baltic-ave 1}})]
      (is (= :sell-house (:action (common/raise-funds gs "A"))))))
  (testing "throws only when there is nothing at all"
    (let [gs (game :shark :owners {0 {:oriental-ave :mortgaged}})]
      (is (thrown? clojure.lang.ExceptionInfo (common/raise-funds gs "A"))))))

(deftest house-options
  (testing "even building: only the lowest-count properties in a group"
    (let [gs (game :shark :owners {0 {:mediterranean-ave 1 :baltic-ave 0}})]
      (is (= [:baltic-ave] (map :name (common/house-options gs "A"))))))
  (testing "no monopoly, no options"
    (let [gs (game :shark :owners {0 {:mediterranean-ave 0}})]
      (is (empty? (common/house-options gs "A"))))))

(deftest trades
  (let [gs (game :shark :owners {0 {:mediterranean-ave 0}
                                 1 {:baltic-ave 0 :oriental-ave :mortgaged}})]
    (testing "face-ratio counts mortgaged properties at mortgage value"
      (is (= 2 (common/face-ratio gs {:trade/from-player "B"
                                      :trade/to-player   "A"
                                      :trade/asking      {:properties #{:mediterranean-ave}}
                                      :trade/offering    {:properties #{:oriental-ave}
                                                          :cash       70}}))))
    (testing "gives-monopoly?"
      (is (common/gives-monopoly? gs {:trade/from-player "B"
                                      :trade/to-player   "A"
                                      :trade/asking      {:properties #{:mediterranean-ave}}}))
      (is (not (common/gives-monopoly? gs {:trade/from-player "A"
                                           :trade/to-player   "B"
                                           :trade/asking      {:properties #{:oriental-ave}}}))))
    (testing "already-proposed? matches the engine's proposal transaction"
      (let [offer {:trade/to-player "B"
                   :trade/asking    {:properties #{:baltic-ave}}
                   :trade/offering  {:cash 100}}
            gs2   (update gs :transactions conj
                          {:type :trade :status :proposal :to "B" :from "A"
                           :asking {:properties #{:baltic-ave}} :offering {:cash 100}})]
        (is (not (common/already-proposed? gs "A" offer)))
        (is (common/already-proposed? gs2 "A" offer))))))
