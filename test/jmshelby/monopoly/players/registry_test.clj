(ns jmshelby.monopoly.players.registry-test
  (:require [clojure.test :refer :all]
            [jmshelby.monopoly.core :as core]
            [jmshelby.monopoly.players.registry :as registry]
            [jmshelby.monopoly.players.shark :as shark]))

(deftest registry-entries
  (testing "every profile has what a UI and the engine need"
    (doseq [p registry/profiles]
      (is (keyword? (:id p)))
      (is (string? (:label p)))
      (is (string? (:description p)))
      (is (fn? (:decide p)))))
  (testing "ids are unique and include the new profiles"
    (is (= (count registry/profiles) (count registry/by-id)))
    (is (every? registry/by-id [:steady :cautious :impulsive :railroad-baron :shark])))
  (testing "unknown ids throw"
    (is (thrown? clojure.lang.ExceptionInfo (registry/decide-fn :nope)))))

(deftest init-game-state-with-profiles
  (testing "a count still gives every seat the default profile"
    (let [gs (core/init-game-state 3)]
      (is (= ["A" "B" "C"] (map :id (:players gs))))
      (is (every? #(= registry/default-profile (:profile %)) (:players gs)))))
  (testing "profile ids pick decide functions per seat"
    (let [gs (core/init-game-state [:shark :cautious])]
      (is (= [:shark :cautious] (map :profile (:players gs))))
      (is (= shark/decide (-> gs :players first :function)))
      (is (every? #(= 1500 (:cash %)) (:players gs)))))
  (testing "a custom function without a profile is marked :custom"
    (let [f  (fn [& _] {:action :done})
          gs (core/init-game-state [{:function f} :shark])]
      (is (= :custom (-> gs :players first :profile)))
      (is (= f (-> gs :players first :function))))))
