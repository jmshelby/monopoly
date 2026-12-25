# CLAUDE.md - Monopoly Game Engine

## Project Overview
This is a Clojure-based Monopoly game engine with a pluggable player API. The project implements core Monopoly game logic including property management, player actions, card effects, and game state management.

## Project Structure
- `src/jmshelby/monopoly/` - Main source code
  - `core.cljc` - Game engine and state management
  - `definitions.cljc` - Board and property definitions
  - `player.cljc` - Player logic and actions
  - `cards.cljc` - Card deck and effects
  - `trade.cljc` - Trading and proposal system
  - `util.cljc` - Utility functions
  - `players/steady.cljc` - Original AI player (the default profile)
- `simulation.cljc` - Game simulation and batch analysis
- `test/` - Test files mirroring source structure
- `deps.edn` - Clojure dependencies and aliases

## Development Commands

### Running Tests
```bash
clojure -M:test
```

### REPL Development
```bash
clojure -M:repl
```

### Running Simulations
```bash
clojure -M:sim -g 1000  # Run 1000 games
clojure -M:sim -g 500 -p 3 -s 2000  # 500 games, 3 players, safety 2000
clojure -M:sim -g 1000 -P shark,steady,steady,steady  # Pit player profiles against each other
clojure -M:sim -g 1000 -S 42  # Replayable: same master seed, same games
```

### Reproducing a Game
All randomness (dice, card and auction shuffles, impulsive player, sim seat order) goes through `rng.cljc`. Bind `rng/*rng*` and it is reproducible; unbound, it falls back to `clojure.core`.
- Every game from `rand-game-end-state` / `rand-game-state` returns its `:seed` (also in `:exception`). Replay it with `(core/rand-game-end-state seats 1500 {:seed n})`.
- The sim CLI prints its master seed (random unless `-S`) and lists replay seeds for exception and failsafe games.
- Tests that play random games use the `seeded` fixture (`test/.../test_seed.clj`). A failure shows `seed=N`; rerun with `MONOPOLY_SEED=N clojure -M:test`. Draw game seeds with `(seeds n)` before `pmap`.
- New random code should call `rng/rand`, `rng/rand-int`, `rng/rand-nth` or `rng/shuffle`, never `clojure.core` directly. That goes for custom player functions too, or their games won't replay.

## Current Implementation Status

### Completed Features
- Basic dice roll and movement
- Property purchase and rent collection
- House/hotel building with monopoly rules
- Player bankruptcy detection and raise-funds workflow
- Jail mechanics (go to jail, get out of jail)
- Card system with multiple decks
- Trading/proposal system
- Auction system for declined property purchases
  - Sequential bidding with configurable increments
  - AI players with intelligent bidding strategies
  - Complete transaction tracking and analytics
- **Proactive Property Management**
  - House selling during player turns (with even distribution validation)
  - Property mortgaging for strategic cash flow
  - Property unmortgaging to complete monopolies
  - Comprehensive test coverage (42 tests)
  - Performance-optimized AI integration
- **Deferred Effects Cards System** (NEW)
  - Utility cards with special dice multipliers (10x dice roll instead of 4x/10x)
  - Railroad cards with fixed rent multipliers (2x base rent)
  - Functional composition approach using rent adjustment functions
  - Elegant card-to-rent-calculation pipeline with minimal code changes
  - Comprehensive test coverage (47 tests total)
- Game analysis and summary functions
- Exception handling in game simulations

### In Progress
- Property acquisition workflow for mortgaged assets
- Advanced AI strategies for proactive property management

### Future Features
- HTTP interface for remote players
- Advanced auction mechanics
- Additional deferred effects card types
- Obscure rule implementations

## Key Files to Understand

### Core Game Logic
- `core.cljc` `init-game-state` - Game state schema and structure
- `player.cljc` - Player action handlers
- `definitions.cljc` - Board layout and property definitions

### Critical Game Execution Functions in core.cljc

#### `init-game-state` (core.cljc, line 302)
Creates initial game state for a new Monopoly game.
- **Input**: a player count, or a seq of player specs, one per seat (profile id like `:shark`, or `{:profile .. :function ..}`)
- **Output**: Complete initial game state map
- **Key details**: Players start with $1500, position 0 (GO), `:playing` status, and a `:profile`; a count gives every seat the steady profile

#### `rand-game-end-state` (core.cljc, line 389)
**PRIMARY SIMULATION FUNCTION** - Runs complete games to completion with robust error handling.
- **Input**: `players` (count or player specs, as in `init-game-state`), `failsafe-thresh` (max iterations, default 2000), optional `{:seed n}`
- **Output**: Final game state (completed, failed, or exception)
- **Exception handling**: Comprehensive error capture including message, type, stack trace, iteration count, player states
- **Failsafe protection**: Prevents infinite games with iteration limit
- **Returns special keys**: `:exception` for errors, `:failsafe-stop` for timeouts, `:seed` always

#### `rand-game-state` (core.cljc, line 331)
Returns game state after a specific number of iterations (for testing).
- **Input**: `players` (count or player specs), `n` (iterations to run), optional `{:seed n}`
- **Output**: Game state after exactly `n` iterations
- **Use case**: Testing specific game scenarios or mid-game analysis

#### `advance-board` (core.cljc, line 146)
**CORE GAME ENGINE** - Advances game by exactly one turn/action.
- **Input**: Current game state
- **Output**: Updated game state after one player action
- **Key logic**: Game completion checks, player AI decision calls, action dispatch, turn management
- **Action types**: `:done`, `:roll`, `:buy-house`, `:sell-house`, `:mortgage-property`, `:unmortgage-property`, `:trade-proposal`, jail actions

#### `move-to-cell` (core.cljc, line 16)
Moves current player to specific cell and applies all effects.
- **Input**: `game-state`, `new-cell` (destination), `driver` (reason), optional `allowance?`
- **Output**: Updated game state after move and cell effects
- **Key effects**: GO allowance ($200), rent collection, taxes, card draws, property options

#### `apply-dice-roll` (core.cljc, line 116)
Processes dice roll and moves current player.
- **Input**: `game-state`, `new-roll` (dice vector)
- **Output**: Updated game state after roll effects
- **Key logic**: Jail on 3rd double, board wrapping, delegates to `move-to-cell`

### Game Simulation System (simulation.cljc)

#### `run-simulation` (simulation.cljc, line 335)
**BATCH SIMULATION ENGINE** - Runs large numbers of games using core.async for performance.
- **Input**: `num-games`, `players` (count, default 4, or player specs; specs get seats shuffled per game), `safety-threshold` (default 1500)
- **Output**: Comprehensive statistics map
- **Key features**: Parallel processing with backpressure, memory efficient, progress reporting
- **Uses**: `rand-game-end-state` for each individual game

#### `analyze-game-outcome` (simulation.cljc, line 73)
Analyzes individual game results and extracts statistics.
- **Input**: Single game state from `rand-game-end-state`
- **Output**: Statistics map with winner, transaction counts, auction data, exception status
- **Exception tracking**: Checks `:exception` key and extracts error message

#### `print-simulation-results` (simulation/output.cljc, line 6)
Displays comprehensive simulation report including exception details.
- **Exception reporting**: Shows count/percentage of games with exceptions
- **Exception breakdown**: Lists each unique exception message with frequency
- **Only displays**: Exception section when exceptions actually occur

### Testing
- All test files follow the same namespace structure as source
- Tests use `cognitect.test-runner`
- **IMPORTANT**: Tests should NOT depend on or rely on the steady player logic (`players/steady.cljc`) or any other AI profile unless the test is specifically testing that profile. Use dedicated test player functions with predictable, controlled behavior for testing game mechanics.

## Deferred Effects Cards Architecture

### Overview
The deferred effects system implements special Monopoly cards that modify rent calculations when players land on utilities or railroads. This system uses functional composition to elegantly integrate special rent adjustments without complex state management.

### Key Components

**Card Format** (`definitions.cljc`):
```clojure
;; Utility card - 10x dice multiplier
{:card/effect :move
 :card.move/cell [[:type :property] [:type :utility]]
 :card.rent/dice-multiplier 10}

;; Railroad card - 2x rent multiplier  
{:card/effect :move
 :card.move/cell [[:type :property] [:type :railroad]]
 :card.rent/multiplier 2}
```

**Function Creation** (`cards.cljc`, around line 249):
Cards create rent adjustment functions using a simple `cond` expression:
- `:card.rent/dice-multiplier` → Creates function that replaces rent with `multiplier × new_dice_roll`
- `:card.rent/multiplier` → Creates function that multiplies existing rent by fixed amount
- Default → Uses `identity` function (no change)

**Application** (`core.cljc`, line 83):
The move-to-cell function applies the adjustment: `(rent-adjustment rent)` before payment processing.

### Design Benefits
- **Minimal Code Changes**: Only touches 3 functions across 2 files
- **Functional Composition**: Uses functions as first-class values
- **No State Management**: No retained cards or cleanup required
- **Extensible**: Easy to add new rent adjustment types
- **Self-Documenting**: `(rent-adjustment rent)` clearly shows intent

## Development Notes
- Uses Clojure 1.12.0
- Functional programming approach with immutable game state
- Modular design allows for pluggable player strategies
- Current branch: `correct-bankrupt-logic` - working on bankruptcy mechanics

## AI Player Development
See `players/steady.cljc` for an example AI implementation. Players need to implement decision functions for:
- Property purchases
- Trading proposals
- Auction bidding (evaluates property value, cash reserves, and affordability)
- Bankruptcy fund-raising (house selling, property mortgaging)
- Building purchases
- **Proactive property management** (house selling, mortgaging, unmortgaging)

### Player Profiles
Built-in profiles live in `players/` and are listed, in display order, in `players/registry.cljc` (id, label, description, difficulty, decide fn). UIs such as the web app read the registry.
- `steady` - medium: the original player; buys everything, builds right away with little reserve, simple monopoly trades (default when a game is created from a player count)
- `cautious` - easy: big cash cushion, never proposes trades
- `impulsive` - easy: buys everything, overbids, random trade offers (uses `rng/rand`)
- `railroad-baron` - experimental: hoards railroads/utilities and cash
- `shark` - hard: monopoly-driven valuation, trades for groups, builds to 3 houses

Shared helpers (lookups, monopoly checks, landing weights, a raise-funds fallback that never throws while assets remain, trade valuation and dedup) are in `players/common.cljc`.

Creating games with profiles:
```clojure
(core/init-game-state [:shark :steady :cautious])      ;; one spec per seat
(core/init-game-state [{:function my-decide} :shark])  ;; custom fn -> :profile :custom
(core/rand-game-end-state [:shark :steady :steady :steady] 1500)
```
Each player carries a `:profile` key. Bulk simulations shuffle seats per game and report win rate by profile:
```bash
clojure -M:sim -g 1000 -P shark,steady,steady,steady
```

To add a profile: write `players/<name>.cljc` with a `decide` fn that handles every method (`:take-turn`, `:property-option`, `:auction-bid`, `:trade-proposal`, `:raise-funds`, `:acquisition`), add it to the registry, add unit tests (opponents via `players/test_helpers.clj` stubs, not another profile), and add it to a lineup in `players/profiles_robustness_test.clj`.

### Performance Notes
- Steady player includes caching optimizations for property lookups
- Pre-computes action candidates to reduce decision overhead
- Proactive selling/mortgaging currently commented out in normal turns (retained for bankruptcy)

## Code Style Guidelines

### Formatting
- **CRITICAL**: NO TRAILING WHITESPACE anywhere in any file
  - Empty lines must contain zero characters - no trailing whitespace (spaces or tabs)
  - Populated lines must not end with trailing spaces or tabs
  - This applies to ALL lines in ALL files (code, tests, documentation)
- Use completely empty lines for visual separation
- Maintain consistent indentation with spaces (not tabs)
- **Before submitting any code**: Verify all lines end cleanly with no trailing whitespace