namespace Domino

module Board =
    let private empty values = Tree.empty values

    /// Places the initial tile on an empty board. Doubles become a 4-branch spinner.
    let lead =
        function
        | Tile(x, y) as tile when x = y -> Node(tile, x |> List.replicate 4 |> empty)
        | tile -> Node(tile, tile |> Tile.values |> empty)

    /// Returns the spinner tile on the board, if one has been played.
    let rec spinner =
        function
        | Empty -> None
        | Node(tile, edges) when edges.Length > 2 -> Some tile
        | Node(_, edges) -> edges |> List.map snd |> List.tryPick spinner

    let rec private intersect =
        function
        | _, [] -> None
        | Tile(x, y), (value, Empty) :: _ when value = x || value = y -> Some value
        | tile, _ :: edges -> intersect (tile, edges)

    /// Attaches `tile` to `target` on `tree`. The first double played anywhere becomes the spinner.
    let attach tile target tree =
        let create value =
            match tile, spinner tree with
            | Tile(x, y), None when x = y -> Node(tile, x |> List.replicate 3 |> empty)
            | _ -> Node(tile, tile |> Tile.values |> ListExtensions.removeOne value |> empty)

        let rec loop =
            function
            | Empty -> Empty
            | Node(t, edges) when t = target ->
                match intersect (tile, edges) with
                | None -> Node(t, edges)
                | Some value ->
                    let edge = value, create value
                    Node(t, edge :: (ListExtensions.removeOne (value, Empty) edges))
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

    /// Counts the total pip value of all open endpoints, accounting for spinner and leaf doubles.
    let rec count tree =
        let edgeValue =
            function
            | value, Empty -> value
            | _, subtree -> count subtree

        match tree with
        | Empty -> 0
        | Node(_, edges) when edges.Length > 2 ->
            // Spinner: if more than 2 edges are still empty, only 2 of those empty edges count.
            // Once 2 or more branches are attached, only attached branches count.
            let emptyEdges, attachedEdges = List.partition (snd >> (=) Empty) edges

            let countedEmpty =
                if emptyEdges.Length > 2 then
                    List.take 2 emptyEdges
                else
                    []

            countedEmpty @ attachedEdges |> List.sumBy edgeValue
        | Node(Tile(x, y), [ _, Empty ]) when x = y ->
            // Leaf double exposed at an end counts both ends.
            x + y
        | Node(_, edges) -> List.sumBy edgeValue edges

    /// Returns the All Fives score for the board (multiple of 5, or 0 otherwise).
    let score tree =
        let total = count tree
        if total % 5 = 0 then total else 0
