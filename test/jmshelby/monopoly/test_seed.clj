(ns jmshelby.monopoly.test-seed
  "Seeded randomness for tests that play random games.

  Use the seeded fixture: every test then runs under one seed,
  shown in any failure report as seed=N. Rerun with
  MONOPOLY_SEED=N to replay exactly what failed."
  (:require [clojure.test :refer [testing]]
            [jmshelby.monopoly.rng :as rng]))

(defn- env-seed []
  (some-> (System/getenv "MONOPOLY_SEED") parse-long))

(defn seeded
  "clojure.test fixture: bind the rng to MONOPOLY_SEED, or a
  random seed, and name it in the test's context."
  [f]
  (let [seed (or (env-seed) (rng/new-seed))]
    (rng/with-seed seed
      (testing (str "seed=" seed " (replay with MONOPOLY_SEED=" seed ")")
        (f)))))

(defn seeds
  "n game seeds, drawn in order from the bound rng. Draw them
  before going parallel (pmap), so results don't depend on
  thread scheduling."
  [n]
  (doall (repeatedly n rng/new-seed)))
