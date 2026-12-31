module Domino.Tests.Board

open Xunit
open FsUnitTyped
open Domino

module tryFind =
    [<Fact>]
    let ``returns None for Empty tree`` () =
        Board.tryFind (fun _ _ -> true) Empty |> shouldEqual None

    [<Fact>]
    let ``returns matching tile anywhere in tree`` () =
        let child = Node(Tile(2, 3), [ 3, Empty ])
        let tree = Node(Tile(1, 2), [ 1, Empty; 2, child ])

        Board.tryFind (fun tile _ -> tile = Tile(2, 3)) tree
        |> shouldEqual (Some(Tile(2, 3)))

    [<Fact>]
    let ``returns None when no tile matches`` () =
        let tree = Node(Tile(1, 2), [ 1, Empty; 2, Empty ])

        Board.tryFind (fun tile _ -> tile = Tile(6, 6)) tree
        |> shouldEqual None

module attachWith =
    let private simpleCreate tile value _ =
        Node(tile, tile |> Tile.values |> ListExtensions.removeOne value |> Tree.empty)

    [<Fact>]
    let ``returns Empty when tree is Empty`` () =
        Board.attachWith simpleCreate (Tile(1, 2)) (Tile(0, 1)) Empty
        |> shouldEqual Empty

    [<Fact>]
    let ``does not modify tree when target is absent`` () =
        let tree = Node(Tile(0, 1), [ 0, Empty; 1, Empty ])

        Board.attachWith simpleCreate (Tile(0, 2)) (Tile(6, 6)) tree
        |> shouldEqual tree

    [<Fact>]
    let ``does not modify tree when tile shares no open edge with target`` () =
        let tree = Node(Tile(0, 1), [ 0, Empty; 1, Empty ])

        Board.attachWith simpleCreate (Tile(5, 6)) (Tile(0, 1)) tree
        |> shouldEqual tree

    [<Fact>]
    let ``replaces matching open edge with node produced by createNode`` () =
        let tree = Node(Tile(0, 1), [ 0, Empty; 1, Empty ])

        Board.attachWith simpleCreate (Tile(1, 4)) (Tile(0, 1)) tree
        |> shouldEqual (Node(Tile(0, 1), [ 1, Node(Tile(1, 4), [ 4, Empty ]); 0, Empty ]))

module edges =
    [<Fact>]
    let ``returns empty list for Empty tree`` () =
        Board.edges Empty |> shouldEqual ([] : (Tile * int) list)

    [<Fact>]
    let ``returns all open tile-value pairs across subtrees`` () =
        let child = Node(Tile(1, 4), [ 4, Empty ])
        let tree = Node(Tile(0, 1), [ 1, child; 0, Empty ])

        Board.edges tree
        |> shouldEqual [ Tile(1, 4), 4; Tile(0, 1), 0 ]
