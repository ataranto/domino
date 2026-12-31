# Domino — Design, Architecture, and Idiomatic F# Report

## 1. Architecture Overview

The solution is organized into three clean projects targeting `net11.0`:

| Project | Role | Files |
|---|---|---|
| `src/Domino` | Pure domain library (no I/O) | `Types.fs`, `Board.fs`, `Rules.fs`, `SimpleRules.fs`, `Game.fs` |
| `src/Domino.Console` | Interactive CLI loop | `Program.fs` |
| `src/Domino.Test` | Unit + property-based tests (xUnit + FsCheck + FsUnit) | `Types.fs`, `Board.fs`, `SimpleRules.fs`, `Game.fs` |

### Core Design Strengths
- **Functional core / imperative shell**: All game logic lives in pure functions under `Domino`. Side effects (`Random`, console I/O) are isolated at the edges (`Program.fs` and `SimpleRules.shuffle`).
- **Event-sourced Decider (`decideWith` / `evolve`)**: State transitions emit typed `Event` lists and fold purely through `evolve`, making event replay and deterministic testing straightforward.
- **Injectable randomness**: `decideWith shuffleFn` allows `SimpleRules.fs` tests to inject deterministic shuffles and verify full games with FsCheck.
- **Decoupled board engine**: `Domino.Board` holds rule-agnostic tree helpers (`tryFind`, `attachWith`, `edges`), while All Fives–specific mechanics (`lead`, `spinner`, `attach`, `count`, `score`) live inside `Domino.SimpleRules.Board`.
- **Record over inheritance**: `Rules<'TState, 'TAction, 'TError>` abstracts rule sets as a plain record of functions instead of an interface or class hierarchy.
- **Strong test invariants**: The `[<Theory>]` + `FsCheck.Check.One` suite guarantees 2, 3, and 4 player coverage while verifying 28-tile conservation, event-replay determinism, multiple-of-5 scoring, and termination.

---

## 2. Suggestions for More Idiomatic F#

### High Value: Make Illegal States Unrepresentable

1. **Use a non-empty structure (zipper) for `Playing.Players`**
   - Currently `Playing.Players` is `(Player * PlayerState) list`, and `ActivePlayer` calls `this.Players.Head` (`src/Domino/SimpleRules.fs`). `evolve`, `actionScore`, and `decideWith` also rely on `.Head` / `.Tail` and `List.find`.
   - Representing turn order as:
     ```fsharp
     type Playing =
         {
             Active: Player * PlayerState
             Others: (Player * PlayerState) list
             Board: Tree
             Tiles: Tile list
         }
     ```
     eliminates the partial `.Head` / `.Tail` calls and statically guarantees at least one player exists during play.

2. **Split `Action` into lobby actions and gameplay moves**
   - `SimpleRules.Action` currently mixes `AddPlayer`, `StartGame`, `Lead`, and `Attach`.
   - This forces dead branches (`| AddPlayer _ | StartGame -> ...`) in `applyBoardAction`, `playedTile`, and `decideWith`, plus a `failwithf "Unexpected non-tile action..."` inside `evolve` for `TilePlayed`.
   - Separating `Move = Lead of Tile | Attach of tile: Tile * target: Tile` and carrying `Move` in `TilePlayed` removes those impossible branches and lets the compiler check exhaustiveness cleanly.

3. **Canonicalize `Tile` construction**
   - `Tile of int * int` allows both `Tile(1, 5)` and `Tile(5, 1)` and doesn't constrain pip bounds (`0..6`).
   - Adding a smart constructor (e.g., `Tile.create x y` returning `Tile(min x y, max x y)` or `Result`/`option`) ensures equality and matching are always canonical.

### Medium Value: Totality, Efficiency, and Clarity

4. **Avoid `List` append (`@`) and partial `List` functions**
   - `rotateToActive` in `startRoundEvent` appends with `acc @ [ x ]`, which is quadratic; use `List.findIndex` + `List.splitAt` (or cons and `List.rev`).
   - `deal` uses `List.take` / `List.skip`, which throw if the deck has fewer than `count * handSize` tiles.
   - `players |> List.find (fun (p, _) -> p = ...) |> snd` is repeated across `SimpleRules.fs`, `Program.fs`, and tests. A small `tryFindPlayer` / `findScore` helper reduces repetition (and keying maps by `Player.Id` avoids tying identity to the full `Player` record).

5. **Use `System.Random.Shared` / `List.randomShuffle` in `shuffle`**
   - `SimpleRules.shuffle` allocates a new `System.Random()` on every call and sorts by random keys (`O(n log n)`).
   - `System.Random.Shared` (or `List.randomShuffle` in modern .NET) avoids allocations and produces a uniform Fisher–Yates shuffle in `O(n)`.

6. **Drop unused aliases in `SimpleRules.fs`**
   - `let weight = Tile.weight` and `let tilePipSum = Tile.pipSum` are thin re-exports of `Tile` functions (`tilePipSum` isn't used anywhere in `SimpleRules.fs`). Call `Tile.weight` and `Tile.pipSum` directly.

7. **Use `Domino.Game` consistently (or remove it)**
   - `Program.fs` calls `rules.start`, `rules.actions`, and `rules.play` directly rather than `Game.start`, `Game.actions`, and `Game.play`. Either route `Program.fs` through `Game` or drop the module if a 3-line wrapper isn't needed.

### Low Value: Polish & Consistency

8. **Standardize on `FsUnitTyped` in tests**
   - `SimpleRules.fs` opens both `FsUnit.Xunit` (`should equal`) and `FsUnitTyped` (`shouldEqual`). Using `FsUnitTyped` everywhere gives compile-time type checking and avoids `obj` boxing mismatches on `Result` values (such as `should equal (Ok 2)` failing in `Game.fs`).

9. **Keep `namespace` / `module` declarations consistent**
   - `Types.fs`, `Board.fs`, `Rules.fs`, and `Game.fs` use `namespace Domino`, while `SimpleRules.fs` uses `module Domino.SimpleRules` (which is valid F# and idiomatic for a single-module file, though worth keeping consistent if more rule modules are added).

10. **Pretty-print board/actions in `Domino.Console`**
    - `Program.fs` prints raw `%A` output for `state.Board` and `action`. Small formatting helpers would make interactive play significantly easier to read while keeping domain types free of presentation logic.

---

## 3. Summary

The codebase is already well-structured, concise, and idiomatic F#: pure domain logic, algebraic types, composable functions, event-sourced transitions, and strong property-based tests. The highest-leverage improvements are tightening the `Playing` / `Action` / `TilePlayed` types to eliminate unreachable branches and partial `.Head` / `failwithf` calls, replacing `System.Random()` allocation in `shuffle`, and standardizing the test suite on `FsUnitTyped`.
