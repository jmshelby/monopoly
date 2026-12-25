# CLAUDE.md - Monopoly Game Engine

Clojure/ClojureScript (`.cljc`) Monopoly engine with a pluggable player API. Game state is one immutable map that `core/advance-board` steps forward an action at a time (the README shows its shape). The monopoly-web app runs this code in the browser, so keep shared code working in cljs.

## Commands
```bash
clojure -M:test                                      # All tests (kaocha)
clojure -M:test --focus jmshelby.monopoly.core-test  # One namespace
clojure -M:sim -g 1000                               # Simulate 1000 games, print stats
clojure -M:sim -g 500 -p 3 -s 2000                   # 3 players, failsafe at 2000 iterations
clojure -M:sim -g 1000 -P shark,steady,steady,steady # Pit profiles against each other
clojure -M:sim -g 1000 -S 42                         # Replayable: same seed, same games
```

## Layout
Under `src/jmshelby/monopoly/`, with tests mirroring it in `test/`:
- `core.cljc` - game state, turns, movement; `rand-game-end-state` plays a whole game
- `definitions.cljc` - board, properties, cards
- `player.cljc` - payments, raising funds, bankruptcy
- `property.cljc` - property transfers, including mortgaged ones
- `cards.cljc` - card decks and effects
- `trade.cljc` - trade proposals
- `util.cljc` - lookups, buying, auctions, houses, mortgages
- `rng.cljc` - all randomness
- `players/` - AI profiles, with shared helpers in `common.cljc`
- `simulation.cljc`, `simulation/` - bulk simulations, their CLI and report
- `analysis.cljc` - summarizing a finished game

## Rules
- **No trailing whitespace** in any file, blank lines included. Check with `git diff --check`.
- **Randomness** goes through `rng/rand`, `rng/rand-int`, `rng/rand-nth` or `rng/shuffle`, never `clojure.core`, or games stop replaying. That includes custom player functions.
- **Tests of game mechanics use stub player functions**, not `steady` or any other AI profile. Only a profile's own tests should depend on how it plays.

## Easy to get wrong
- `make-requisite-payment` moves the cash itself. Its follow-up function should only record the transaction, and doesn't run if the player goes bankrupt.
- `:player-index` is the seat in `:players`. Number the players before filtering out bankrupt ones.
- Player maps are snapshots. After changing the game state, look the player up again before using their cash or properties.
- Engine functions that would create circular requires (`move-to-cell`, `make-requisite-payment`) are called through `(:functions game-state)`.
- A card can change the rent it leads to (`:card.rent/multiplier`, `:card.rent/dice-multiplier`). `cards.cljc` turns that into a function, which `move-to-cell` applies to the rent.

## Reproducing a Game
With `rng/*rng*` bound a game is reproducible. Unbound, it falls back to `clojure.core`.
- Every game returns its `:seed` (also in `:exception`). Replay it with `(core/rand-game-end-state seats 1500 {:seed n})`, using the same seats in the same order.
- The sim prints its master seed, plus replay seeds for games that threw or hit the failsafe.
- Tests that play random games use the `seeded` fixture (`test_seed.clj`). A failure shows `seed=N`; rerun with `MONOPOLY_SEED=N clojure -M:test`. Draw game seeds with `(seeds n)` before `pmap`.
- Engine or player changes can change what a seed plays, so seeds only replay on the same code.

## Player Profiles
`players/registry.cljc` lists the profiles with their descriptions and difficulty; the web app reads it too. The default is `steady`. Seats take a profile id or a custom function:
```clojure
(core/init-game-state 4)                                ; 4 steady players
(core/init-game-state [:shark {:function my-decide}])   ; one spec per seat
```

To add a profile:
1. Write `players/<name>.cljc` with a `decide` function that handles `:take-turn`, `:property-option`, `:auction-bid`, `:trade-proposal`, `:raise-funds` and `:acquisition`.
2. Add it to the registry.
3. Add unit tests, with opponents from `players/test_helpers.clj`.
4. Add it to a lineup in `players/profiles_robustness_test.clj`.
