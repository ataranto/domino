# Dominoes Game Refactor: Progress Review & Completion Plan

**Date:** September 2026  
**Target Platform:** .NET 10 (`net10.0`), F#  
**Branch:** `refactor-gemini`

---

## 1. Executive Summary & Progress Review

This branch refactors the original Domino codebase from a legacy event-sourcing and OOP interface model into modern, idiomatic F#.

### What Has Been Accomplished
1. **Platform & Tooling Upgrade:**
   - Upgraded solution and projects to .NET 10 (`net10.0`).
   - Modernized test packages (`xunit` 2.9.3, `FsUnit.xUnit` 7.1.1, `FsCheck.xUnit` 3.3.4).
2. **Rules Abstraction Modernization:**
   - Converted the object-oriented `IRules<'TState, 'TAction>` interface into a functional **Record of Functions** pattern:
     ```fsharp
     type Rules<'TState, 'TAction> =
         { start: Player list -> Result<'TState, string>
           actions: 'TState -> 'TAction list
           play: 'TAction -> 'TState -> Result<'TState, string> }
     ```
   - Eliminated class wrappers (`Impl()`) and object upcasting (`:> Rules<_,_>`).
3. **Decider Pattern Adoption (`SimpleRules.fs`):**
   - Introduced `decide: Action -> State -> Result<Event list, Error>` and `evolve: State -> Event -> State`.
   - Replaced complex circular sequence navigation with list-head rotation (`ActivePlayer = fst this.Players.Head`).
   - Implemented core "All Fives" mechanics:
     - End-of-turn board endpoint scoring (multiples of 5).
     - Empty hand (domino) and blocked round resolution.
     - Automatic boneyard drawing and turn advancement when a player has no legal moves.
     - Play to 150 points.
4. **Console Runner & Test Suite:**
   - Restored interactive CLI gameplay in `Domino.Console` (hand rendering, action preview with scores, game loop).
   - Restored test suite in `Domino.Test` (21 passing tests covering 2-4 player games to completion, initial deals, weighting, and block detection).

---

## 2. Gap Analysis & Current Issues

While the core game functions end-to-end, several architectural deficiencies, rule inaccuracies, and code smells remain:

### 2.1 Impure `evolve` & Event Under-Representation (Decider Anti-Pattern)
- In strict Decider / Event Sourcing patterns, `evolve` must be a **pure, deterministic projection** without side-effects.
- Currently, `evolve` in `SimpleRules.fs` performs non-deterministic operations:
  - Invokes `startNewRound`, which calls `System.Random()` to shuffle tiles.
  - Automatically draws tiles from the boneyard and advances turns inside recursive helper functions within `evolve`.
  - Triggers domino scoring and game completion without emitting explicit domain events.
- The `Event` type is incomplete: only `PlayerAdded`, `GameStarted`, `TileLed`, and `TileAttached` exist. Missing first-class events include:
  - `TileDrawn of Player * Tile`
  - `TurnPassed of Player`
  - `PointsScored of Player * int * Reason`
  - `RoundFinished of Winner: Player option * Scores: (Player * int) list`
  - `GameFinished of Winner: Player * FinalScores: (Player * int) list`

### 2.2 Board Modeling & "All Fives" Spinner Deficiencies
- Comparing with the original `Board.fs` from `master`:
  - **Attached Doubles as Spinners:** In All Fives, the *first* double played (whether led or attached later) serves as the **spinner**, opening up to 4 branches. Currently, `SimpleRules.fs` only creates a 4-branch spinner if a double is led at the very start of the game.
  - **Leaf Double Pip Summing:** In All Fives rules, an exposed double at an end counts **both** ends towards the board score (e.g., `[4|4]` exposed at a leaf counts 8 points). Currently, attached doubles only expose 1 edge and count only 4 points.

### 2.3 Console Application Workarounds
- In `src/Domino.Console/Program.fs`:
  - `actionScore` calculates potential points by speculatively running `rules.play action (Playing state)`. If an action triggers a round end or shuffle, this speculative execution can cause discrepancies.
  - The `Finished` state holds no payload (`Finished`), forcing the console runner to manually recalculate who won, who had what score, and re-run `rules.play` to extract final pip sums.
  - Tile pip summation logic (`tilePipSum`) is duplicated between `Program.fs` and `SimpleRules.fs`.

### 2.4 Code Hygiene & F# Idioms
- `Types.fs` shadows the global `List` module with `module List = let rec remove ...`, which is non-tail-recursive and pollutes standard list functions.
- `type Error = unit` provides zero context when an action fails.
- Untracked file `src/Domino.Test/SimpleRules.fs` exists in the repository with duplicated tests.
- `Game.fs` is a trivial 5-line passthrough that adds minimal value unless expanded into a proper workflow engine.

---

## 3. Detailed Refactoring Plan

```
+-------------------------------------------------------------------------------+
| PHASE 1: Domain & Decider Purity                                              |
| - Rich Domain Events (TilePlayed, TileDrawn, RoundEnded, GameWon)              |
| - Pure Evolve (zero I/O or RNG inside evolve)                                 |
| - Typed DomainError (No empty unit errors)                                    |
+-------------------------------------------------------------------------------+
                                      |
                                      v
+-------------------------------------------------------------------------------+
| PHASE 2: Board & Rule Completeness                                            |
| - Complete Spinner logic (first double played anywhere becomes spinner)       |
| - Proper leaf double scoring (double at end counts both ends)                 |
| - Separate Board module from game state orchestration                         |
+-------------------------------------------------------------------------------+
                                      |
                                      v
+-------------------------------------------------------------------------------+
| PHASE 3: Rich State & Console Integration                                     |
| - Finished of GameResult { Winner; FinalScores; RoundHistory }                |
| - Clean action preview without speculative state mutation                     |
| - Consolidated pip counting & scoring helpers                                 |
+-------------------------------------------------------------------------------+
                                      |
                                      v
+-------------------------------------------------------------------------------+
| PHASE 4: Idiomatic Polish & Test Expansion                                   |
| - Refactor List.remove to tail-recursive ListExtensions.removeOne            |
| - Consolidate tests; add FsCheck property-based tests for game invariance     |
| - Clean up untracked files and unused script files                            |
+-------------------------------------------------------------------------------+
```

---

## 4. Phase-by-Phase Implementation Steps

### Phase 1: Decider Purity and Typed Domain Events

1. **Expand `DomainError`:**
   ```fsharp
   type DomainError =
       | InvalidPlayerCount of int
       | DuplicatePlayerId of int
       | NotPlayerTurn of expected: Player * actual: Player
       | InvalidMove of Action
       | GameAlreadyFinished
   ```

2. **Enrich `Event` Discriminated Union:**
   ```fsharp
   type Event =
       | PlayerAdded of Player
       | GameStarted of Player list
       | RoundStarted of RoundNumber: int * Hands: Map<Player, Tile list> * Boneyard: Tile list
       | TilePlayed of Player * Action * BoardScore: int
       | TileDrawn of Player * Tile
       | TurnPassed of Player
       | RoundEnded of Winner: Player option * PointsAwarded: (Player * int) list
       | GameWon of Winner: Player * FinalScores: (Player * int) list
   ```

3. **Separate Randomness / Side-Effects from State Evolution:**
   - Shuffling and dealing happen outside `evolve` (in `startRound` / `decide` or an orchestration layer).
   - `evolve` becomes completely deterministic: `State -> Event -> State`. Replaying the same sequence of events produces the identical game state every time.

---

### Phase 2: Board Engine & Scoring Accuracy

1. **Extract Dedicated `Board` Module:**
   - Move board tree logic (`lead`, `attach`, `edges`, `validActions`, `score`) out of `SimpleRules.fs` into a dedicated, testable `Board.fs`.
2. **Implement Full Spinner Mechanics:**
   - Track `Spinner: Tile option`.
   - The first double played (lead or attached) becomes the spinner, opening up to 4 branches once both sides are attached.
   - Non-spinner doubles placed crosswise: when exposed at the end of a branch, count both pip ends (e.g. `double 4` counts 8 points if open).
3. **Port Master Branch Board Tests:**
   - Re-enable the comprehensive board test cases from `master:src/Domino.Test/Board.fs` to guarantee rule fidelity.

---

### Phase 3: Enriched State Models & Console Streamlining

1. **Payload on Terminal State:**
   ```fsharp
   type GameResult =
       { Winner: Player
         Scores: (Player * int) list }

   type State =
       | Waiting of Player list
       | Playing of Playing
       | Finished of GameResult
   ```
2. **Refactor `Domino.Console/Program.fs`:**
   - Remove speculative execution and duplicate pip-counting logic.
   - Use explicit pattern matching on `Finished result` to cleanly display the winner and standings without secondary rules queries.
   - Provide a clean query function `Rules.actionScore: Action -> Playing -> int` to preview scores safely.

---

### Phase 4: Idiomatic F# Polish & Test Hardening

1. **Clean Up `Types.fs`:**
   - Replace the shadowed `module List` with a safe extension (e.g., `List.removeOne` or `List.removeFirst`) using tail recursion:
     ```fsharp
     module List =
         let removeFirst predicate list =
             let rec loop acc = function
                 | [] -> List.rev acc
                 | x :: xs when predicate x -> List.rev acc @ xs
                 | x :: xs -> loop (x :: acc) xs
             loop [] list
     ```
2. **Clean Repository State:**
   - Track or remove `src/Domino.Test/SimpleRules.fs`.
   - Ensure clean build with zero warnings under standard compilation.
3. **Add Property-Based Tests (`FsCheck`):**
   - Invariant 1: Total tiles across all players' hands + boneyard + board always equals 28.
   - Invariant 2: A round always terminates (either via empty hand or block).
   - Invariant 3: `evolve` is idempotent and deterministic given the same event sequence.

---

## 5. Verification Checklist

- [ ] `dotnet build` compiles cleanly with zero warnings across all projects.
- [ ] `dotnet test` executes all existing unit tests and new board/spinner test suites.
- [ ] `dotnet run --project src/Domino.Console` runs an interactive game to completion with accurate board rendering and score accounting.
- [ ] Automated full game simulations (2, 3, and 4 players) execute thousands of random games without deadlock or invalid state transitions.
