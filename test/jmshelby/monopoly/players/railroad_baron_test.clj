(ns jmshelby.monopoly.players.railroad-baron-test
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.players.common :as common]
            [jmshelby.monopoly.players.railroad-baron :as baron]
            [jmshelby.monopoly.players.test-helpers :refer [game]]))

(deftest buying
  (let [gs (game :railroad-baron :cash {0 210})]
    (is (= :buy (:action (baron/decide gs "A" :property-option {:property (common/prop-def gs :reading-railroad)}))))
    (is (= :decline (:action (baron/decide gs "A" :property-option {:property (common/prop-def gs :st-james-place)}))))))

(deftest auctions
  (let [gs (game :railroad-baron :cash {0 1500})]
    (is (= :bid (:action (baron/decide gs "A" :auction-bid {:property (common/prop-def gs :b&o-railroad)
                                                            :required-bid 380 :highest-bid 370}))))
    (is (= :decline (:action (baron/decide gs "A" :auction-bid {:property (common/prop-def gs :boardwalk)
                                                                :required-bid 380 :highest-bid 370}))))))

(deftest never-trades-railroads-away
  (let [gs (game :railroad-baron :owners {0 {:short-line-railroad 0}})]
    (is (= :decline (:action (baron/decide gs "A" :trade-proposal
                                           {:trade/from-player "B"
                                            :trade/to-player   "A"
                                            :trade/asking      {:properties #{:short-line-railroad}}
                                            :trade/offering    {:cash 2000}}))))))

(deftest proposes-for-railroads
  (let [gs    (game :railroad-baron :cash {0 1500}
                    :owners {0 {:mediterranean-ave 0}
                             1 {:short-line-railroad 0}})
        offer (baron/proposal gs "A" 1500)]
    (is (= "B" (:trade/to-player offer)))
    (is (= {:properties #{:short-line-railroad}} (:trade/asking offer)))))
