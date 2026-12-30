module Domino.SimpleRules

type Action =
    | AddPlayer of Player
    | StartGame
    | Lead of Tile
    | Attach of Tile * Tile

type DomainError =
    | InvalidPlayerCount of int
    | DuplicatePlayerId of int
    | NotPlayerTurn of expected: Player * actual: Player
    | InvalidMove of Action
    | GameAlreadyFinished
    | InvalidStateForAction of Action

type GameResult =
    {
        Winner: Player
        Scores: (Player * int) list
    }

type Event =
    | PlayerAdded of Player
    | GameStarted of Player list
    | RoundStarted of Hands: (Player * Tile list) list * Boneyard: Tile list
    | TilePlayed of Player * Action * BoardScore: int
    | TileDrawn of Player * Tile
    | TurnPassed of Player
    | RoundEnded of Winner: Player option * PointsAwarded: (Player * int) list
    | GameWon of GameResult

type State =
    | Waiting of Player list
    | Playing of Playing
    | Finished of GameResult

and Playing =
    {
        Players: (Player * PlayerState) list
        Board: Tree
        Tiles: Tile list
    }

    member this.ActivePlayer = fst this.Players.Head

type Decide = Action -> State -> Result<Event list, DomainError>
type Evolve = State -> Event -> State

let handSize = 7
let winningScore = 150

let tiles =
    let maxValue = 6

    set [
        for x in 0..maxValue do
            for y in x..maxValue do
                Tile(x, y)
    ]

let weight = Tile.weight
let tilePipSum = Tile.pipSum

module Board =
    /// Places the initial tile on an empty board. Doubles become a 4-branch spinner.
    let lead =
        function
        | Tile(x, y) as tile when x = y -> Node(tile, x |> List.replicate 4 |> Tree.empty)
        | tile -> Node(tile, tile |> Tile.values |> Tree.empty)

    /// Returns the spinner tile on the board, if one has been played.
    let spinner = Domino.Board.tryFind (fun _ edges -> edges.Length > 2)

    /// Attaches `tile` to `target` on `tree`. The first double played anywhere becomes the spinner.
    let attach tile target tree =
        let createNode t value currentTree =
            match t, spinner currentTree with
            | Tile(x, y), None when x = y -> Node(t, x |> List.replicate 3 |> Tree.empty)
            | _ -> Node(t, t |> Tile.values |> ListExtensions.removeOne value |> Tree.empty)

        Domino.Board.attachWith createNode tile target tree

    /// Returns all open `(tile, pipValue)` endpoints on the board.
    let edges = Domino.Board.edges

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

let shuffle xs =
    let random = System.Random()
    List.sortBy (fun _ -> random.Next()) xs

let deal (players: Player list) (tileList: Tile list) =
    let count = List.length players

    let hands =
        tileList
        |> List.chunkBySize handSize
        |> List.take count
        |> List.zip players
        |> Map.ofList

    hands, List.skip (count * handSize) tileList

let validActionsFor player board (players: (Player * PlayerState) list) =
    match List.tryFind (fun (p, _) -> p = player) players with
    | None -> []
    | Some(_, ps) ->
        match board with
        | Empty ->
            if ps.Tiles.IsEmpty then
                []
            else
                ps.Tiles |> List.maxBy Tile.weight |> Lead |> List.singleton
        | node ->
            node
            |> Board.edges
            |> List.allPairs ps.Tiles
            |> List.choose (function
                | Tile(x, y) as tile, (target, value) when x = value || y = value -> Some(Attach(tile, target))
                | _ -> None)
            |> List.distinct

let private applyBoardAction action board =
    match action with
    | Lead tile -> Board.lead tile
    | Attach(tile, target) -> Board.attach tile target board
    | AddPlayer _
    | StartGame -> board

let private playedTile =
    function
    | Lead tile -> Some tile
    | Attach(tile, _) -> Some tile
    | AddPlayer _
    | StartGame -> None

/// Purely previews the points the active player would score for `action` in `playing`.
let actionScore action (playing: Playing) =
    match playedTile action with
    | None -> 0
    | Some tile ->
        let newBoard = applyBoardAction action playing.Board
        let boardPoints = Board.score newBoard
        let remainingTiles = ListExtensions.removeOne tile (snd playing.Players.Head).Tiles

        if remainingTiles.IsEmpty then
            let dominoBonus =
                playing.Players.Tail
                |> List.collect (fun (_, ps) -> ps.Tiles)
                |> List.sumBy Tile.pipSum

            boardPoints + dominoBonus
        else
            boardPoints

let private startRoundEvent shuffleFn (players: (Player * PlayerState) list) =
    let pList = List.map fst players
    let hands, boneyard = tiles |> Set.toList |> shuffleFn |> deal pList

    let active, _ =
        pList
        |> List.map (fun p -> p, hands.[p])
        |> List.maxBy (fun (_, hand) -> hand |> List.map Tile.weight |> List.max)

    let rec rotateToActive acc =
        function
        | [] -> acc
        | (p, _) :: _ as rest when p = active -> rest @ acc
        | x :: xs -> rotateToActive (acc @ [ x ]) xs

    let orderedHands =
        pList
        |> List.map (fun p -> p, hands.[p])
        |> rotateToActive []

    RoundStarted(orderedHands, boneyard)

let evolve: Evolve =
    fun state event ->
        match state, event with
        | Waiting players, PlayerAdded player -> Waiting(player :: players)
        | Waiting _, GameStarted pList ->
            Playing
                {
                    Players = pList |> List.map (fun p -> p, { Tiles = []; Score = 0 })
                    Board = Empty
                    Tiles = []
                }
        | Playing playing, RoundStarted(orderedHands, boneyard) ->
            let scoresByPlayer =
                playing.Players
                |> List.map (fun (p, ps) -> p, ps.Score)
                |> Map.ofList

            let newPlayers =
                orderedHands
                |> List.map (fun (p, hand) ->
                    let score = Map.tryFind p scoresByPlayer |> Option.defaultValue 0
                    p, { Tiles = hand; Score = score })

            Playing
                {
                    Players = newPlayers
                    Board = Empty
                    Tiles = boneyard
                }
        | Playing playing, TilePlayed(player, action, points) ->
            let newBoard = applyBoardAction action playing.Board

            let tile =
                match playedTile action with
                | Some t -> t
                | None -> failwithf "Unexpected non-tile action %A in TilePlayed" action

            let updatedPlayers =
                let active, ps = playing.Players.Head

                if active <> player then
                    failwithf "Expected active player %A but got %A" active player

                let updatedPs =
                    { ps with
                        Tiles = ListExtensions.removeOne tile ps.Tiles
                        Score = ps.Score + points
                    }

                playing.Players.Tail @ [ active, updatedPs ]

            Playing
                { playing with
                    Players = updatedPlayers
                    Board = newBoard
                }
        | Playing playing, TileDrawn(player, tile) ->
            let updatedPlayers =
                playing.Players
                |> List.map (fun (p, ps) ->
                    if p = player then
                        p, { ps with Tiles = tile :: ps.Tiles }
                    else
                        p, ps)

            Playing
                { playing with
                    Players = updatedPlayers
                    Tiles = ListExtensions.removeOne tile playing.Tiles
                }
        | Playing playing, TurnPassed _ ->
            Playing
                { playing with
                    Players = playing.Players.Tail @ [ playing.Players.Head ]
                }
        | Playing playing, RoundEnded(_, pointsAwarded) ->
            let awardMap = Map.ofList pointsAwarded

            let updatedPlayers =
                playing.Players
                |> List.map (fun (p, ps) ->
                    let bonus = Map.tryFind p awardMap |> Option.defaultValue 0
                    p, { ps with Score = ps.Score + bonus })

            Playing
                { playing with
                    Players = updatedPlayers
                    Board = Empty
                }
        | Playing _, GameWon result -> Finished result
        | _ -> failwithf "Unexpected event %A in state %A" event state

let private finishRoundEvents shuffleFn (playing: Playing) (winner: Player option) (pointsAwarded: (Player * int) list) =
    let roundEndEvent = RoundEnded(winner, pointsAwarded)
    let afterRoundEnd = evolve (Playing playing) roundEndEvent

    match afterRoundEnd with
    | Playing updatedPlaying ->
        let scores = updatedPlaying.Players |> List.map (fun (p, ps) -> p, ps.Score)

        if List.exists (fun (_, s) -> s >= winningScore) scores then
            let gameWinner, _ = List.maxBy snd scores
            [ roundEndEvent; GameWon { Winner = gameWinner; Scores = scores } ]
        else
            [ roundEndEvent; startRoundEvent shuffleFn updatedPlaying.Players ]
    | _ -> [ roundEndEvent ]

let decideWith (shuffleFn: Tile list -> Tile list) : Decide =
    fun action state ->
        match state, action with
        | Waiting players, AddPlayer player ->
            if List.exists (fun p -> p.Id = player.Id) players then
                Error(DuplicatePlayerId player.Id)
            else
                Ok [ PlayerAdded player ]
        | Waiting players, StartGame ->
            let count = List.length players

            if count >= 2 && count <= 4 then
                let initialPlayers = players |> List.map (fun p -> p, { Tiles = []; Score = 0 })
                Ok [ GameStarted players; startRoundEvent shuffleFn initialPlayers ]
            else
                Error(InvalidPlayerCount count)
        | Playing playing, (Lead _ | Attach _) ->
            let active = playing.ActivePlayer
            let valid = validActionsFor active playing.Board playing.Players

            if not (List.contains action valid) then
                Error(InvalidMove action)
            else
                let newBoard = applyBoardAction action playing.Board
                let points = Board.score newBoard
                let playEvent = TilePlayed(active, action, points)

                match evolve (Playing playing) playEvent with
                | Playing afterPlay ->
                    let activePs =
                        afterPlay.Players
                        |> List.find (fun (p, _) -> p = active)
                        |> snd

                    if activePs.Tiles.IsEmpty then
                        let roundScore =
                            afterPlay.Players
                            |> List.filter (fun (p, _) -> p <> active)
                            |> List.collect (fun (_, ps) -> ps.Tiles)
                            |> List.sumBy Tile.pipSum

                        let endEvents = finishRoundEvents shuffleFn afterPlay (Some active) [ active, roundScore ]
                        Ok(playEvent :: endEvents)
                    else
                        let rec advanceTurn currPlaying checkedCount accEvents =
                            if checkedCount >= List.length currPlaying.Players then
                                let minPlayer, _ =
                                    currPlaying.Players
                                    |> List.minBy (fun (_, ps) -> ps.Tiles |> List.sumBy Tile.pipSum)

                                let roundScore =
                                    currPlaying.Players
                                    |> List.filter (fun (p, _) -> p <> minPlayer)
                                    |> List.collect (fun (_, ps) -> ps.Tiles)
                                    |> List.sumBy Tile.pipSum

                                let endEvents =
                                    finishRoundEvents shuffleFn currPlaying (Some minPlayer) [ minPlayer, roundScore ]

                                List.rev accEvents @ endEvents
                            else
                                let candidate = currPlaying.ActivePlayer
                                let candidateActions = validActionsFor candidate currPlaying.Board currPlaying.Players

                                if not candidateActions.IsEmpty then
                                    List.rev accEvents
                                else
                                    match currPlaying.Tiles with
                                    | drawn :: _ ->
                                        let drawEvent = TileDrawn(candidate, drawn)

                                        match evolve (Playing currPlaying) drawEvent with
                                        | Playing nextPlaying -> advanceTurn nextPlaying checkedCount (drawEvent :: accEvents)
                                        | _ -> List.rev (drawEvent :: accEvents)
                                    | [] ->
                                        let passEvent = TurnPassed candidate

                                        match evolve (Playing currPlaying) passEvent with
                                        | Playing nextPlaying ->
                                            advanceTurn nextPlaying (checkedCount + 1) (passEvent :: accEvents)
                                        | _ -> List.rev (passEvent :: accEvents)

                        let followUpEvents = advanceTurn afterPlay 0 []
                        Ok(playEvent :: followUpEvents)
                | _ -> Ok [ playEvent ]
        | Finished _, _ -> Error GameAlreadyFinished
        | Waiting _, _ -> Error(InvalidStateForAction action)
        | Playing _, (AddPlayer _ | StartGame) -> Error(InvalidStateForAction action)

let decide: Decide = decideWith shuffle

let rules: Rules<State, Action, DomainError> =
    {
        start =
            fun players ->
                let state = Waiting []
                let actions = List.map AddPlayer players @ [ StartGame ]

                let folder result action =
                    match result with
                    | Error err -> Error err
                    | Ok st ->
                        match decide action st with
                        | Error err -> Error err
                        | Ok events -> Ok((st, events) ||> List.fold evolve)

                (Ok state, actions) ||> List.fold folder

        actions =
            function
            | Waiting _ -> [ StartGame ]
            | Playing playing -> validActionsFor playing.ActivePlayer playing.Board playing.Players
            | Finished _ -> []

        play =
            fun action state ->
                match decide action state with
                | Error err -> Error err
                | Ok events -> Ok((state, events) ||> List.fold evolve)
    }
