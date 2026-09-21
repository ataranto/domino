module Domino.SimpleRules

type Action =
    | AddPlayer of Player
    | StartGame
    | Lead of Tile
    | Attach of Tile * Tile

type Event =
    | PlayerAdded of Player
    | GameStarted of Player list
    | TileLed of Player * Tile
    | TileAttached of Player * Tile * Tile

type Error = unit

type State =
    | Waiting of Player list
    | Playing of Playing
    | Finished

and Playing =
    {
        Players: (Player * PlayerState) list
        Board: Tree
        Tiles: Tile list
    }

    member this.ActivePlayer = fst this.Players.Head

type Decide = Action -> State -> Result<Event list, Error>
type Evolve = State -> Event -> State

let handSize = 7

let tiles =
    let maxValue = 6

    [
        for x in 0..maxValue do
            for y in x..maxValue do
                Tile(x, y)
    ]
    |> set

let weight =
    function
    | Tile(x, y) -> x = y, x + y, max x y

let tilePipSum (Tile(x, y)) = x + y

let boardScore (board: Tree) =
    let rec collectOpenEnds =
        function
        | Empty -> []
        | Node(Tile(x, y), edges') ->
            let emptyEdges = edges' |> List.filter (fun (_, tree) -> tree = Empty)
            let subEdges = edges' |> List.collect (fun (_, tree) -> tree |> collectOpenEnds)

            if emptyEdges.IsEmpty then
                subEdges
            else
                let effectiveEmptyEdges =
                    if x = y && emptyEdges.Length > 2 then
                        emptyEdges |> List.take 2
                    else
                        emptyEdges

                let localValues = effectiveEmptyEdges |> List.map fst
                localValues @ subEdges

    let ends = collectOpenEnds board
    let sum = List.sum ends
    if sum % 5 = 0 then sum else 0

let shuffle xs =
    let random = System.Random()
    List.sortBy (fun _ -> random.Next()) xs

let edges board =
    let rec loop result =
        function
        | Empty -> result
        | Node(tile, edges') ->
            edges'
            |> List.collect (function
                | value, Empty -> (tile, value) :: result
                | _, tree -> tree |> loop result)

    board |> loop List.empty

let deal (players: Player list) (tileList: Tile list) =
    let hands =
        tileList
        |> List.chunkBySize handSize
        |> List.take (players |> List.length)
        |> List.zip players
        |> Map.ofList

    hands, List.skip (List.length players * handSize) tileList

let validActionsFor player board (players: (Player * PlayerState) list) =
    match players |> List.tryFind (fun (p, _) -> p = player) with
    | None -> []
    | Some(_, ps) ->
        match board with
        | Empty -> ps.Tiles |> List.maxBy weight |> Lead |> List.singleton
        | node ->
            node
            |> edges
            |> List.allPairs ps.Tiles
            |> List.choose (function
                | Tile(x, y) as tile, (target, value) when x = value || y = value -> Some(Attach(tile, target))
                | _ -> None)
            |> List.distinct

let decide: Decide =
    fun action state ->
        match state, action with
        | Waiting players, AddPlayer player ->
            if List.exists (fun p -> p.Id = player.Id) players then
                Error()
            else
                Ok [ PlayerAdded player ]
        | Waiting players, StartGame ->
            if List.length players >= 2 && List.length players <= 4 then
                Ok [ GameStarted players ]
            else
                Error()
        | Playing playing, Lead tile ->
            let active = playing.ActivePlayer
            let actions = validActionsFor active playing.Board playing.Players

            if List.contains (Lead tile) actions then
                Ok [ TileLed(active, tile) ]
            else
                Error()
        | Playing playing, Attach(tile, target) ->
            let active = playing.ActivePlayer
            let actions = validActionsFor active playing.Board playing.Players

            if List.contains (Attach(tile, target)) actions then
                Ok [ TileAttached(active, tile, target) ]
            else
                Error()
        | _ -> Error()

let startNewRound (players: (Player * PlayerState) list) =
    let pList = players |> List.map fst
    let hands, boneyard = tiles |> Set.toList |> shuffle |> deal pList

    let newPlayers =
        players |> List.map (fun (p, ps) -> p, { Tiles = hands.[p]; Score = ps.Score })

    let active, _ =
        newPlayers
        |> List.maxBy (fun (_, ps) -> ps.Tiles |> List.map weight |> List.max)

    let rec rotateToActive acc rest =
        match rest with
        | [] -> acc
        | (p, ps) :: xs when p = active -> (p, ps) :: (acc @ xs)
        | x :: xs -> rotateToActive (acc @ [ x ]) xs

    let rotatedPlayers = rotateToActive [] newPlayers

    Playing
        {
            Players = rotatedPlayers
            Board = Empty
            Tiles = boneyard
        }

let evolve: Evolve =
    fun state event ->
        match state, event with
        | Waiting players, PlayerAdded player -> Waiting(player :: players)
        | Waiting _, GameStarted pList ->
            let players = pList |> List.map (fun p -> p, { Tiles = []; Score = 0 })
            startNewRound players
        | Playing playing, (TileLed(player, tile) | TileAttached(player, tile, _)) ->
            let newBoard =
                match event with
                | TileLed(_, t) ->
                    match t with
                    | Tile(x, y) when x = y -> Node(t, x |> List.replicate 4 |> List.map (fun v -> v, Empty))
                    | Tile(x, y) -> Node(t, t |> Tile.values |> List.map (fun v -> v, Empty))
                | TileAttached(_, t, target) ->
                    let intersect es (Tile(x, y)) =
                        es |> List.pick (fun (v, _) -> if v = x || v = y then Some v else None)

                    let create value =
                        value, Node(t, t |> Tile.values |> List.removeFirst value |> Tree.empty)

                    let rec loop =
                        function
                        | Empty -> Empty
                        | Node(nd, es) when nd = target ->
                            t
                            |> intersect es
                            |> fun value -> Node(nd, (value |> create) :: (es |> List.removeFirst (value, Empty)))
                        | Node(nd, es) -> Node(nd, es |> List.map (fun (v, tree) -> v, tree |> loop))

                    playing.Board |> loop
                | _ -> failwith "Unexpected event"

            let points = boardScore newBoard

            let active, ps = playing.Players.Head

            let updatedPs =
                { ps with
                    Tiles = ps.Tiles |> List.removeFirst tile
                    Score = ps.Score + points
                }

            let playersWithPlayedTile = (active, updatedPs) :: playing.Players.Tail

            if updatedPs.Tiles.IsEmpty then
                let roundScore =
                    playing.Players.Tail
                    |> List.collect (fun (_, (ps: PlayerState)) -> ps.Tiles)
                    |> List.sumBy tilePipSum

                let finalPlayers =
                    (active,
                     { updatedPs with
                         Score = updatedPs.Score + roundScore
                     })
                    :: playing.Players.Tail

                if finalPlayers |> List.exists (fun (_, (ps: PlayerState)) -> ps.Score >= 150) then
                    Finished
                else
                    startNewRound finalPlayers
            else
                let rec findNextActive
                    (currBoneyard: Tile list)
                    currBoard
                    (players: (Player * PlayerState) list)
                    checkedCount
                    =
                    if checkedCount >= List.length players then
                        let minPlayer, _ =
                            players
                            |> List.minBy (fun (_, (ps: PlayerState)) -> ps.Tiles |> List.sumBy tilePipSum)

                        let roundScore =
                            players
                            |> List.filter (fun (p, _) -> p <> minPlayer)
                            |> List.collect (fun (_, (ps: PlayerState)) -> ps.Tiles)
                            |> List.sumBy tilePipSum

                        let finalPlayers =
                            players
                            |> List.map (fun (p, (ps: PlayerState)) ->
                                if p = minPlayer then
                                    (p,
                                     { ps with
                                         Score = ps.Score + roundScore
                                     })
                                else
                                    (p, ps))

                        if finalPlayers |> List.exists (fun (_, (ps: PlayerState)) -> ps.Score >= 150) then
                            Finished
                        else
                            startNewRound finalPlayers
                    else
                        let activeP, ps = players.Head
                        let valid = validActionsFor activeP currBoard players

                        if not valid.IsEmpty then
                            Playing
                                {
                                    Players = players
                                    Board = currBoard
                                    Tiles = currBoneyard
                                }
                        else
                            match currBoneyard with
                            | drawn :: restBoneyard ->
                                let updatedPs = { ps with Tiles = drawn :: ps.Tiles }
                                let updatedPlayers = (activeP, updatedPs) :: players.Tail
                                findNextActive restBoneyard currBoard updatedPlayers checkedCount
                            | [] ->
                                let rotated = players.Tail @ [ players.Head ]
                                findNextActive currBoneyard currBoard rotated (checkedCount + 1)

                let initialRotated = playersWithPlayedTile.Tail @ [ playersWithPlayedTile.Head ]
                findNextActive playing.Tiles newBoard initialRotated 0
        | _ -> failwithf "Unexpected event %A in state %A" event state

let rules: Rules<State, Action> =
    {
        start =
            fun players ->
                let state = Waiting []
                let actions = (players |> List.map AddPlayer) @ [ StartGame ]

                let folder result action =
                    match result with
                    | Error err -> Error err
                    | Ok st ->
                        match decide action st with
                        | Error _ -> Error "bad list of players"
                        | Ok events -> Ok((st, events) ||> List.fold evolve)

                (Ok state, actions) ||> List.fold folder

        actions =
            function
            | Waiting _ -> [ StartGame ]
            | Playing playing -> validActionsFor playing.ActivePlayer playing.Board playing.Players
            | Finished -> []

        play =
            fun action state ->
                match state |> decide action with
                | Error _ -> Error "Invalid action"
                | Ok events -> Ok((state, events) ||> List.fold evolve)
    }
