module Domino.Tests.Game

open Xunit
open FsUnitTyped

open Domino

[<Fact>]
let ``Game forwards start, actions, and play to the provided Rules`` () =
    let stubRules: Rules<int, string, string> =
        {
            start = fun ps -> Ok ps.Length
            actions = fun s -> [ sprintf "state:%d" s ]
            play = fun action s -> Ok(s + action.Length)
        }

    let players = [ { Id = 0; Name = "Alice" }; { Id = 1; Name = "Bob" } ]

    Game.start stubRules players |> shouldEqual (Ok 2)
    Game.actions stubRules 2 |> shouldEqual [ "state:2" ]
    Game.play stubRules "move" 2 |> shouldEqual (Ok 6)
