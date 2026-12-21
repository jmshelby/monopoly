(ns jmshelby.monopoly.players.shark-test
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.players.common :as common]
            [jmshelby.monopoly.players.shark :as shark]
            [jmshelby.monopoly.players.test-helpers :refer [game]]))

(defn- option [gs prop-name]
  (:action (shark/decide gs "A" :property-option {:property (common/prop-def gs prop-name)})))

(deftest property-option
  (testing "always grabs a property that blocks an opponent's monopoly"
    (let [gs (game :shark :cash {0 230} :owners {1 {:kentucky-ave 0 :indiana-ave 0}})]
      (is (= :buy (option gs :illinois-ave)))))
  (testing "always grabs a property that completes its own"
    (let [gs (game :shark :cash {0 410} :owners {0 {:park-place 0}})]
      (is (= :buy (option gs :boardwalk)))))
  (testing "otherwise keeps a reserve"
    (let [gs (game :shark :cash {0 410})]
      (is (= :decline (option gs :boardwalk))))
    (let [gs (game :shark :cash {0 1000})]
      (is (= :buy (option gs :boardwalk))))))

(deftest auction-bid
  (let [gs (game :shark :cash {0 1500} :owners {0 {:park-place 0}})
        bw (common/prop-def gs :boardwalk)]
    (testing "pays well over face to finish a group"
      (is (= :bid (:action (shark/decide gs "A" :auction-bid {:property bw :required-bid 700 :highest-bid 690})))))
    (testing "but not past its valuation"
      (is (= :decline (:action (shark/decide gs "A" :auction-bid {:property bw :required-bid 900 :highest-bid 890})))))))

(deftest trade-proposal
  (let [gs (game :shark :owners {0 {:mediterranean-ave 0}
                                 1 {:baltic-ave 0 :oriental-ave 0 :vermont-ave 0}})]
    (testing "refuses to hand over a monopoly, even for a lot of cash"
      (is (= :decline (:action (shark/decide gs "B" :trade-proposal
                                             {:trade/from-player "A"
                                              :trade/to-player   "B"
                                              :trade/asking      {:properties #{:baltic-ave}}
                                              :trade/offering    {:cash 1000}})))
          "B would give A the browns")))
  (let [gs (game :shark :owners {0 {:states-ave 0}
                                 1 {:boardwalk 0}})]
    (testing "takes a deal that's clearly worth it"
      (is (= :accept (:action (shark/decide gs "A" :trade-proposal
                                            {:trade/from-player "B"
                                             :trade/to-player   "A"
                                             :trade/asking      {:properties #{:states-ave}}
                                             :trade/offering    {:cash 200}})))))))

(deftest proposes-for-missing-group-member
  (let [gs    (game :shark :cash {0 1500}
                    :owners {0 {:mediterranean-ave 0 :reading-railroad 0}
                             1 {:baltic-ave 0}})
        offer (shark/proposal gs "A" 1500)]
    (is (= "B" (:trade/to-player offer)))
    (is (= {:properties #{:baltic-ave}} (:trade/asking offer)))
    (is (seq (:trade/offering offer)))
    (testing "doesn't repeat itself once an offer was made"
      (let [gs2 (update gs :transactions conj
                        {:type :trade :status :proposal :to "B" :from "A"
                         :asking (:trade/asking offer) :offering (:trade/offering offer)})]
        (is (not= offer (shark/proposal gs2 "A" 1500)))))))

(deftest building
  (testing "builds up to the target, best rent jump per dollar first"
    (let [gs (game :shark :cash {0 1500}
                   :owners {0 {:mediterranean-ave 0 :baltic-ave 0
                               :boardwalk 0 :park-place 0}})
          d  (shark/decide gs "A" :take-turn {:actions-available #{:done :buy-house}})]
      (is (= :buy-house (:action d)))
      (is (#{:boardwalk :park-place :mediterranean-ave :baltic-ave} (:property-name d)))))
  (testing "mortgages junk to fund houses when short"
    (let [gs (game :shark :cash {0 100}
                   :owners {0 {:mediterranean-ave 0 :baltic-ave 0 :electric-company 0}})
          d  (shark/decide gs "A" :take-turn {:actions-available #{:done :buy-house :mortgage-property}})]
      (is (= {:action :mortgage-property :property-name :electric-company} d)))))

(deftest jail
  (testing "leaves early in the game"
    (let [gs (game :shark)]
      (is (= :jail/bail (:action (shark/decide gs "A" :take-turn {:actions-available #{:done :jail/roll :jail/bail}}))))))
  (testing "stays put once opponents have built"
    (let [gs (game :shark :owners {1 {:boardwalk 3 :park-place 3}})]
      (is (= :jail/roll (:action (shark/decide gs "A" :take-turn {:actions-available #{:done :jail/roll :jail/bail}})))))))
