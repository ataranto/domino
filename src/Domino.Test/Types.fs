module Domino.Tests.Types

open Xunit
open FsUnitTyped
open Domino

module ListExtensions =
    [<Fact>]
    let ``removeOne removes only the first matching occurrence`` () =
        ListExtensions.removeOne 2 [ 1; 2; 3; 2; 4 ]
        |> shouldEqual [ 1; 3; 2; 4 ]

    [<Fact>]
    let ``removeOne returns original list when value is absent`` () =
        ListExtensions.removeOne 9 [ 1; 2; 3 ]
        |> shouldEqual [ 1; 2; 3 ]

    [<Fact>]
    let ``removeOne returns empty list for empty input`` () =
        ListExtensions.removeOne 1 []
        |> shouldEqual ([] : int list)

module Tile =
    [<Fact>]
    let ``values returns both pip values`` () =
        Tile(2, 5) |> Tile.values |> shouldEqual [ 2; 5 ]

    [<Fact>]
    let ``pipSum sums both pip values`` () =
        Tile(2, 5) |> Tile.pipSum |> shouldEqual 7

    [<Fact>]
    let ``isDouble returns true only when both pips match`` () =
        Tile(4, 4) |> Tile.isDouble |> shouldEqual true
        Tile(4, 5) |> Tile.isDouble |> shouldEqual false

    [<Fact>]
    let ``weight ranks doubles above non-doubles and higher sums above lower`` () =
        Tile.weight (Tile(0, 0)) |> shouldBeGreaterThan (Tile.weight (Tile(5, 6)))
        Tile.weight (Tile(6, 6)) |> shouldBeGreaterThan (Tile.weight (Tile(5, 5)))

    [<Fact>]
    let ``weight is unique for each tile in a double-six set`` () =
        let allTiles =
            [ for x in 0..6 do
                  for y in x..6 do
                      Tile(x, y) ]

        allTiles
        |> List.distinctBy Tile.weight
        |> List.length
        |> shouldEqual allTiles.Length

module Tree =
    [<Fact>]
    let ``empty wraps each value with Empty subtree`` () =
        Tree.empty [ 1; 2; 3 ]
        |> shouldEqual [ 1, Empty; 2, Empty; 3, Empty ]
