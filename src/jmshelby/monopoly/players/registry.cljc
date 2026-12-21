(ns jmshelby.monopoly.players.registry
  "The built-in player profiles, in display order. Each entry
  has an id, a label and description for UIs, a difficulty, and
  the decide function the engine calls for that player."
  (:require [jmshelby.monopoly.players.steady :as steady]
            [jmshelby.monopoly.players.cautious :as cautious]
            [jmshelby.monopoly.players.impulsive :as impulsive]
            [jmshelby.monopoly.players.railroad-baron :as railroad-baron]
            [jmshelby.monopoly.players.shark :as shark]))

(def profiles
  [{:id          :steady
    :label       "Steady"
    :difficulty  :medium
    :description "The original all-rounder. Buys everything, builds right away with little reserve, and makes simple trades for monopolies."
    :decide      steady/decide}
   {:id          :cautious
    :label       "Cautious"
    :difficulty  :easy
    :description "Keeps a big cash cushion. Buys and builds only when it's easily affordable, never starts trades, and only takes lopsided ones."
    :decide      cautious/decide}
   {:id          :impulsive
    :label       "Impulsive"
    :difficulty  :easy
    :description "Buys everything, overbids in auctions, builds with no reserve, and fires off random trade offers."
    :decide      impulsive/decide}
   {:id          :railroad-baron
    :label       "Railroad Baron"
    :difficulty  :experimental
    :description "Unproven strategy: collects railroads and utilities at almost any price, hoards cash, and builds only on cheap groups."
    :decide      railroad-baron/decide}
   {:id          :shark
    :label       "Shark"
    :difficulty  :hard
    :description "Plays for monopolies: values properties by what they do for street groups, trades hard to complete its own, blocks yours, and builds fast to three houses."
    :decide      shark/decide}])

(def by-id
  (into {} (map (juxt :id identity) profiles)))

(def default-profile :steady)

(defn decide-fn
  "Decide function for a profile id. Throws on an unknown id."
  [profile-id]
  (or (:decide (by-id profile-id))
      (throw (ex-info "Unknown player profile"
                      {:profile profile-id
                       :known   (mapv :id profiles)}))))
