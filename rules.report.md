# Alternative Approaches for Rule Implementations in F#

This report evaluates architectural patterns for implementing interchangeable, customizable, and extensible game rules in F#, specifically tailored for the Domino codebase.

---

## Executive Summary

Games like Dominoes often feature multiple variants (e.g., Standard Block, All Fives, All Sevens, Mexican Train) with differing setup logic, legal move checks, scoring mechanisms, and end-of-round conditions.

We compare six distinct architectural patterns in F#:

1. **Record of Functions (Functional Strategy Pattern)**
2. **Data-Driven Configuration (Parameter-Based Engine)**
3. **Decider Pattern (Event-Driven State Machine)**
4. **Object-Oriented Interfaces (`abstract member`)**
5. **Static Abstract Interface Members / SRTP (Compile-time Dispatch)**
6. **Free Monad / AST Interpreter Pattern**

---

## 1. Record of Functions (Functional Strategy Pattern)

In F#, a "strategy" is most idiomatically represented as a record containing pure functions.

### Implementation Example

```fsharp
namespace Domino.Architectures.RecordOfFunctions

open Domino

type Rules<'State, 'Action, 'Error> =
    { Start: Player list -> Result<'State, 'Error>
      Actions: 'State -> 'Action list
      Play: 'Action -> 'State -> Result<'State, 'Error>
      IsGameOver: 'State -> bool }

module StandardRules =
    let create (handSize: int) (maxTileValue: int) : Rules<State, Action, string> =
        let start players =
            // Setup logic parameterized by handSize and tile range
            Ok state

        let actions state =
            // Action generation logic
            []

        let play action state =
            // Transition logic
            Ok state

        let isGameOver state =
            // Terminal condition check
            false

        { Start = start
          Actions = actions
          Play = play
          IsGameOver = isGameOver }
```

### Composition & Overriding House Rules
Records of functions make it trivial to create modified rules by copying and updating specific functions:

```fsharp
let standardRules = StandardRules.create 7 6

// Create a variant that changes only the terminal condition
let fastGameRules = 
    { standardRules with 
        IsGameOver = fun state -> state.Players |> Map.exists (fun _ ps -> ps.Tiles.IsEmpty) }
```

* **Pros:** Highly functional, composable, easy unit testing without mocking frameworks, easy to create house-rule variants via record updates (`{ rules with ... }`).
* **Cons:** Type inference requires explicit type signatures if state/action types vary across variants.

---

## 2. Data-Driven Configuration (Parameter-Based Engine)

Instead of passing different functions, represent rules as domain data/configurations passed into a single core game engine.

### Implementation Example

```fsharp
type ScoringMode =
    | NoPoints
    | CountPipTotals
    | MultiplesOfFive

type BoardStyle =
    | SingleLine
    | Spinner
    | MexicanTrain

type RuleConfig =
    { HandSize: int
      MaxTilePip: int
      Scoring: ScoringMode
      BoardType: BoardStyle
      AllowDrawingFromBoneyard: bool }

module Engine =
    let getLegalMoves (config: RuleConfig) (state: State) : Action list =
        match config.BoardType with
        | SingleLine -> (* single-line move calculation *) []
        | Spinner -> (* spinner move calculation *) []
        | MexicanTrain -> (* train move calculation *) []

    let applyMove (config: RuleConfig) (action: Action) (state: State) : Result<State, string> =
        // Engine applies rules based on config flags
        Ok state
```

* **Pros:** Rules are serializable (JSON, DB, Network packets). Simple to configure game lobbies via UI options.
* **Cons:** Engine functions can turn into large `match` expressions if variants diverge radically in fundamental mechanics.

---

## 3. Decider Pattern (Event-Driven State Machine)

Separates rule decisions (`decide`) from state mutations (`evolve`). Rules determine what domain events should occur given a command/action, while state evolution is deterministic.

### Implementation Example

```fsharp
type Decide<'State, 'Action, 'Event, 'Error> = 'Action -> 'State -> Result<'Event list, 'Error>
type Evolve<'State, 'Event> = 'State -> 'Event -> 'State

type RuleSet<'State, 'Action, 'Event, 'Error> =
    { Decide: Decide<'State, 'Action, 'Event, 'Error>
      Evolve: Evolve<'State, 'Event>
      AvailableActions: 'State -> 'Action list }

module AllFivesRules =
    let decide action state =
        match state, action with
        | Playing p, Attach(tile, target) ->
            let events = [ TileAttached(p.Active, tile, target) ]
            let newBoard = (* preview board *) p.Board
            let score = calculateEndPoints newBoard
            if score % 5 = 0 && score > 0 then
                Ok (events @ [ PointsScored(p.Active, score) ])
            else
                Ok events
        | _ -> Error "Invalid action"
```

* **Pros:** Excellent for audit logs, undo/redo, replaying games, network multiplayer, and strict event sourcing.
* **Cons:** Indirect state updates via events add minor structural overhead for simple games.

---

## 4. Object-Oriented Interfaces (`abstract member`)

The pattern currently present in `src/Domino/Rules.fs`.

### Implementation Example

```fsharp
type IRules<'State, 'Action> =
    abstract member Start: Player list -> Result<'State, string>
    abstract member Actions: 'State -> 'Action list
    abstract member Play: 'Action -> 'State -> Result<'State, string>

type StandardRulesImpl() =
    interface IRules<State, Action> with
        member _.Start players = Ok state
        member _.Actions state = []
        member _.Play action state = Ok state
```

* **Pros:** Idiomatic for interoperability with C# and standard dependency injection containers (`IServiceCollection`).
* **Cons:** Requires verbose class wrappers, explicit upcasting (`:> IRules<_,_>`), and prevents partial function composition.

---

## 5. Static Abstract Interface Members / SRTP (Compile-time Dispatch)

F# 7+ supports static abstract members in interfaces, allowing compile-time polymorphic dispatch without interface instance allocations.

### Implementation Example

```fsharp
type IRuleSet<'Self, 'State, 'Action> =
    static abstract member HandSize: int
    static abstract member ValidActions: 'State -> 'Action list
    static abstract member EvaluateMove: 'Action -> 'State -> Result<'State, string>

type StandardRules =
    interface IRuleSet<StandardRules, State, Action> with
        static member HandSize = 7
        static member ValidActions state = []
        static member EvaluateMove action state = Ok state

// Generic game runner parameterized by rule type 'TRules
let inline runTurn<'TRules, 'State, 'Action when 'TRules :> IRuleSet<'TRules, 'State, 'Action>> (action: 'Action) (state: 'State) =
    'TRules.EvaluateMove action state
```

* **Pros:** Zero runtime allocation overhead, maximum execution performance for Monte Carlo Tree Search (MCTS) or AI bot simulations.
* **Cons:** Rule set must be known at compile-time; dynamic runtime rule switching requires wrapping in DUs.

---

## 6. Free Monad / Domain AST Interpreter

Encapsulates rule validation and operations as an abstract syntax tree (AST) data structure evaluated by different interpreters.

### Implementation Example

```fsharp
type RuleOp<'Next> =
    | ValidateMove of Action * (bool -> 'Next)
    | ScoreBoard of Board * (int -> 'Next)
    | DrawTile of Player * (Tile option -> 'Next)

// Rules build an AST computation; interpreters execute it for UI validation, game loop, or AI tree search.
```

* **Pros:** Absolute decoupling of game logic from side effects, execution contexts, and storage.
* **Cons:** Significantly higher conceptual complexity; overkill unless building engine frameworks.

---

## Summary Comparison Matrix

| Pattern | Extensibility | Composability | Performance | Complexity | Best Suited For |
| :--- | :--- | :--- | :--- | :--- | :--- |
| **1. Record of Functions** | High | Excellent | High | Low | **General F# Game Logic (Recommended)** |
| **2. Data-Driven Config** | Medium | Low | High | Low | Multi-variant Lobbies & Options |
| **3. Decider Pattern** | High | High | Medium | Medium | Event-sourced / Networked Games |
| **4. OO Interfaces** | Medium | Low | Medium | Low | C# Interop / DI Integration |
| **5. Static Abstracts / SRTP**| Low | Low | Maximum | High | AI Simulations / High-Perf Engines |
| **6. Free Monad / AST** | High | High | Lower | Very High | Multi-target Engine Frameworks |

---

## Recommendation for Domino Codebase

For this codebase, combining **Record of Functions** with **Data-Driven Configuration** or the **Decider Pattern** offers the optimal balance:

1. **Primary Choice:** Refactor `IRules<'State, 'Action>` into a **Record of Functions** (`Rules<'State, 'Action>`). This eliminates class instances (`Impl()`), upcasting, and allows clean modular variant creation.
2. **For Multiplayer / Networked Play:** Expand the existing **Decider Pattern** (`decide` / `evolve`) in `SimpleRules.fs` to make game events fully first-class and serializable.
