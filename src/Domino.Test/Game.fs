module Domino.Tests.Game

open Xunit
open FsUnit.Xunit

open Domino

[<Fact>]
let ``Game.start should initialize the game state correctly`` () =
    let rules = SimpleRules.rules

    [ { Id = 0; Name = "Alice" }; { Id = 1; Name = "Bob" } ]
    |> Game.start rules
    |> Result.isOk
    |> should be True


[<Fact>]
let ``Game.start should fail if the players list is empty`` () =
    let rules = SimpleRules.rules
    [] |> Game.start rules |> Result.isError |> should be True

[<Fact>]
let ``Game.actions returns valid actions and Game.play advances state`` () =
    let rules = SimpleRules.rules

    let state =
        [ { Id = 0; Name = "Alice" }; { Id = 1; Name = "Bob" } ]
        |> Game.start rules
        |> function
            | Ok s -> s
            | Error err -> failwithf "Expected Ok, got %A" err

    let actions = Game.actions rules state
    actions.IsEmpty |> should be False

    Game.play rules actions.Head state
    |> Result.isOk
    |> should be True
