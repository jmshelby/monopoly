(ns jmshelby.monopoly.simulation.cli
  (:refer-clojure :exclude [format printf])
  (:require [jmshelby.monopoly.simulation :as sim]
            [jmshelby.monopoly.simulation.output :as output]
            [jmshelby.monopoly.players.registry :as registry]
            [jmshelby.monopoly.rng :as rng]
            [jmshelby.monopoly.util.time :as time]
            [jmshelby.monopoly.util.format :refer [format printf]]
            [clojure.pprint :as pprint]
            [clojure.tools.cli :as cli]
            [clojure.string]
            [clojure.core.async :as async :refer [<! go]]))


(def cli-options
  [["-g" "--games GAMES" "Number of games to simulate"
    :default 100
    :parse-fn #(Integer/parseInt %)
    :validate [#(> % 0) "Must be a positive number"]]
   ["-p" "--players PLAYERS" "Number of players per game"
    :default 4
    :parse-fn #(Integer/parseInt %)
    :validate [#(and (>= % 2) (<= % 8)) "Must be between 2 and 8"]]
   ["-P" "--profiles PROFILES" "Comma separated player profiles, one per seat (overrides -p). Seats are shuffled each game."
    :parse-fn (fn [v] (->> (clojure.string/split v #",")
                           (map clojure.string/trim)
                           (remove clojure.string/blank?)
                           (mapv keyword)))
    :validate [#(and (<= 2 (count %) 8) (every? registry/by-id %))
               (str "Must be 2-8 of: "
                    (clojure.string/join ", " (map (comp name :id) registry/profiles)))]]
   ["-s" "--safety THRESHOLD" "Safety threshold for game termination"
    :default 1500
    :parse-fn #(Integer/parseInt %)
    :validate [#(> % 0) "Must be a positive number"]]
   ["-S" "--seed SEED" "Master seed, to replay a run exactly (a random one is picked and printed otherwise)"
    :parse-fn #(Long/parseLong %)
    :validate [#(<= 0 % 4294967295) "Must be between 0 and 4294967295"]]
   ["-h" "--help" "Show this help message"]])

(defn usage [options-summary]
  (->> ["Monopoly Game Simulation"
        ""
        "Usage: simulation [options]"
        ""
        "Options:"
        options-summary
        ""
        "Examples:"
        "  simulation                           # 100 games, 4 players, safety 1500"
        "  simulation -g 1000                   # 1000 games with defaults"
        "  simulation -g 500 -p 3 -s 2000      # 500 games, 3 players, safety 2000"
        "  simulation --games 2000 --players 6  # 2000 games, 6 players"
        "  simulation -g 1000 -P shark,steady,steady,steady  # pit profiles against each other"
        "  simulation -g 1000 -S 42             # replayable: same seed, same games"
        ""]
       (clojure.string/join \newline)))

(defn error-msg [errors]
  (str "The following errors occurred while parsing your command:\n\n"
       (clojure.string/join \newline errors)))

(defn validate-args
  "Validate command line arguments. Either return a map indicating the program
  should exit (with an error message, and optional ok status), or a map
  indicating the action the program should take and the options provided."
  [args]
  (let [{:keys [options arguments errors summary]} (cli/parse-opts args cli-options)]
    (cond
      (:help options) ; help => exit OK with usage summary
      {:exit-message (usage summary) :ok? true}

      errors ; errors => exit with description of errors
      {:exit-message (error-msg errors)}

      ;; Handle backward compatibility with positional arguments
      (and (= 100 (:games options)) (seq arguments))
      (let [games-arg (first arguments)]
        (try
          (let [games (Integer/parseInt games-arg)]
            (if (> games 0)
              {:action :run-simulation
               :options (assoc options :games games)}
              {:exit-message "Number of games must be positive"}))
          (catch NumberFormatException _
            {:exit-message (str "Invalid number: " games-arg)})))

      :else ; failed custom validation => exit with usage summary
      {:action :run-simulation :options options})))

(defn exit [status msg]
  (println msg)
  (System/exit status))

(defn run-and-print-simulation
  "Run simulation and print results with progress reporting.
   Blocks until completion and prints results directly."
  ([num-games] (run-and-print-simulation num-games 4 1500))
  ([num-games players safety-threshold] (run-and-print-simulation num-games players safety-threshold {}))
  ([num-games players safety-threshold opts]
   (println (format "Starting simulation of %d games with %s each (safety: %d)..."
                    num-games
                    (if (number? players)
                      (str players " players")
                      (str "players " (clojure.string/join ", " (map name players))))
                    safety-threshold))
   (let [start-time (time/now)
         output-ch (sim/run-simulation num-games players safety-threshold opts)

         ;; Collect results from output channel with progress reporting
         results (async/<!!
                  (async/go-loop [results []
                                  completed 0]
                    (if-let [result (async/<! output-ch)]
                      (let [new-completed (inc completed)]
                        ;; Progress reporting
                        (when (= 0 (mod new-completed 100))
                          (println (format "Completed %d/%d games..." new-completed num-games)))
                        (recur (conj results result) new-completed))
                      results)))

         ;; Calculate final statistics
         end-time (time/now)
         duration-ms (time/elapsed-ms start-time end-time)
         stats (sim/calculate-statistics results num-games duration-ms)
         duration-seconds (time/elapsed-seconds start-time)]

     (println (format "Simulation completed in %.1f seconds" duration-seconds))
     (output/print-simulation-results stats)
     stats)))

(defn -main
  "Run the simulation and print results"
  [& args]
  (let [{:keys [action options exit-message ok?]} (validate-args args)]
    (if exit-message
      (exit (if ok? 0 1) exit-message)
      (let [{:keys [games players profiles safety seed]} options
            players (or profiles players)
            seed    (or seed (rng/new-seed))]
        (printf "Configuration: %d games, %s, safety threshold %d, seed %d\n"
                games
                (if (number? players)
                  (str players " players")
                  (str "profiles " (clojure.string/join "," (map name players))))
                safety
                seed)
        (println)
        ;; run-and-print-simulation now blocks internally
        (run-and-print-simulation games players safety {:seed seed})))))
