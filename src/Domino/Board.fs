namespace Domino

/// Rule-agnostic tree helpers for domino boards.
module Board =
    let rec private intersect =
        function
        | _, [] -> None
        | Tile(x, y), (value, Empty) :: _ when value = x || value = y -> Some value
        | tile, _ :: edges -> intersect (tile, edges)

    /// Returns the first tile matching `predicate` on its tile and edges.
    let rec tryFind predicate =
        function
        | Empty -> None
        | Node(tile, edges) when predicate tile edges -> Some tile
        | Node(_, edges) -> edges |> List.map snd |> List.tryPick (tryFind predicate)

    /// Attaches `tile` to `target` on `tree` using `createNode` to construct the new subtree.
    let attachWith createNode tile target tree =
        let rec loop =
            function
            | Empty -> Empty
            | Node(t, edges) when t = target ->
                match intersect (tile, edges) with
                | None -> Node(t, edges)
                | Some value ->
                    let edge = value, createNode tile value tree
                    Node(t, edge :: ListExtensions.removeOne (value, Empty) edges)
            | Node(t, edges) -> Node(t, edges |> List.map (fun (v, subtree) -> v, loop subtree))

        loop tree

    /// Returns all open `(tile, pipValue)` endpoints on the board.
    let edges tree =
        let rec loop result =
            function
            | Empty -> result
            | Node(tile, edges') ->
                edges'
                |> List.collect (function
                    | value, Empty -> (tile, value) :: result
                    | _, subtree -> loop result subtree)

        loop [] tree
