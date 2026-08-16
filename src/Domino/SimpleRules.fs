module Domino.SimpleRules

type Action =
    | AddPlayer of Player
    | StartGame
    | Lead of Tile
    | Attach of Tile * Tile

type Event =
    | GameStarted of Player list
    | PlayerAdded of Player
    | RoundStarted
    | TilePlayed of Player * Action

type Error = unit

type State =
    | Waiting of Player list
    | Starting of Starting
    | Playing of Playing
    | Finished

and Starting = { Players: Map<Player, PlayerState> }

and Playing =
    { Players: Map<Player, PlayerState>
      Active: Player
      Board: Tree
      Tiles: Tile list }

type Decide = Action -> State -> Result<Event list, Error>
type Evolve = State -> Event -> State

let handSize = 7

let tiles =
    let maxValue = 6

    [ for x in 0..maxValue do
          for y in x..maxValue do
              Tile(x, y) ]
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
                    if x = y && emptyEdges.Length > 2 then emptyEdges |> List.take 2 
                    else emptyEdges
                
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

let validActionsFor player board (players: Map<Player, PlayerState>) =
    match Map.tryFind player players with
    | None -> []
    | Some ps ->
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

let nextPlayer current (players: Player list) =
    match List.tryFindIndex ((=) current) players with
    | Some idx -> players.[(idx + 1) % players.Length]
    | None -> players.Head

let decide: Decide =
    fun action state ->
        match state, action with
        | Waiting players, AddPlayer player ->
            if List.exists (fun p -> p.Id = player.Id) players then Error ()
            else Ok [ PlayerAdded player ]
        | Waiting players, StartGame ->
            if List.length players >= 2 && List.length players <= 4 then
                Ok [ GameStarted players; RoundStarted ]
            else
                Error ()
        | Playing playing, (Lead _ | Attach _) ->
            let actions = validActionsFor playing.Active playing.Board playing.Players
            if List.contains action actions then
                Ok [ TilePlayed(playing.Active, action) ]
            else
                Error ()
        | _ -> Error ()

let startNewRound (players: Map<Player, PlayerState>) =
    let pList = players |> Map.keys |> List.ofSeq
    let hands, boneyard =
        tiles
        |> Set.toList
        |> shuffle
        |> deal pList

    let nextPlayers =
        players
        |> Map.map (fun p (ps: PlayerState) -> { Tiles = hands.[p]; Score = ps.Score })

    let active =
        nextPlayers
        |> Map.toList
        |> List.maxBy (fun (_, (ps: PlayerState)) -> ps.Tiles |> List.map weight |> List.max)
        |> fst

    Playing
        { Players = nextPlayers
          Active = active
          Board = Empty
          Tiles = boneyard }

let evolve: Evolve =
    fun state event ->
        match state, event with
        | Waiting players, PlayerAdded player -> Waiting(player :: players)
        | Waiting _, GameStarted pList ->
            Starting { Players = pList |> List.map (fun p -> p, { Tiles = []; Score = 0 }) |> Map.ofList }
        | Starting _, GameStarted pList ->
            Starting { Players = pList |> List.map (fun p -> p, { Tiles = []; Score = 0 }) |> Map.ofList }
        | Waiting ps, RoundStarted ->
            let players = ps |> List.map (fun p -> p, { Tiles = []; Score = 0 }) |> Map.ofList
            startNewRound players
        | Starting s, RoundStarted ->
            startNewRound s.Players
        | Playing playing, TilePlayed(player, action) ->
            let tile =
                match action with
                | Lead t -> t
                | Attach(t, _) -> t
                | AddPlayer _
                | StartGame -> failwith "Invalid action"

            let newBoard =
                match action with
                | Lead t ->
                    match t with
                    | Tile(x, y) when x = y -> Node(t, x |> List.replicate 4 |> List.map (fun v -> v, Empty))
                    | Tile(x, y) -> Node(t, t |> Tile.values |> List.map (fun v -> v, Empty))
                | Attach(t, target) ->
                    let intersect es (Tile(x, y)) =
                        es |> List.pick (fun (v, _) -> if v = x || v = y then Some v else None)
                    let create value =
                        value, Node(t, t |> Tile.values |> List.remove value |> Tree.empty)
                    let rec loop =
                        function
                        | Empty -> Empty
                        | Node(nd, es) when nd = target ->
                            t
                            |> intersect es
                            |> fun value -> Node(nd, (value |> create) :: (es |> List.remove (value, Empty)))
                        | Node(nd, es) -> Node(nd, es |> List.map (fun (v, tree) -> v, tree |> loop))
                    playing.Board |> loop
                | AddPlayer _
                | StartGame -> failwith "Invalid action"

            let points = boardScore newBoard

            let updatedPlayerState =
                let ps = playing.Players.[player]
                { ps with Tiles = ps.Tiles |> List.remove tile; Score = ps.Score + points }

            let playersWithPlayedTile =
                Map.add player updatedPlayerState playing.Players

            if updatedPlayerState.Tiles.IsEmpty then
                let roundScore =
                    playersWithPlayedTile
                    |> Map.remove player
                    |> Map.toList
                    |> List.collect (fun (_, (ps: PlayerState)) -> ps.Tiles)
                    |> List.sumBy tilePipSum

                let finalPlayers =
                    playersWithPlayedTile
                    |> Map.change player (Option.map (fun (ps: PlayerState) -> { ps with Score = ps.Score + roundScore }))

                if finalPlayers |> Map.exists (fun _ (ps: PlayerState) -> ps.Score >= 150) then
                    Finished
                else
                    startNewRound finalPlayers
            else
                let pList = playing.Players |> Map.keys |> List.ofSeq
                let rec findNextActive currBoneyard currBoard currPlayers currActive checkedCount =
                    if checkedCount >= pList.Length then
                        let minPlayer =
                            currPlayers
                            |> Map.toList
                            |> List.minBy (fun (_, (ps: PlayerState)) -> ps.Tiles |> List.sumBy tilePipSum)
                            |> fst
                        let roundScore =
                            currPlayers
                            |> Map.remove minPlayer
                            |> Map.toList
                            |> List.collect (fun (_, (ps: PlayerState)) -> ps.Tiles)
                            |> List.sumBy tilePipSum

                        let finalPlayers =
                            currPlayers
                            |> Map.change minPlayer (Option.map (fun (ps: PlayerState) -> { ps with Score = ps.Score + roundScore }))

                        if finalPlayers |> Map.exists (fun _ (ps: PlayerState) -> ps.Score >= 150) then
                            Finished
                        else
                            startNewRound finalPlayers
                    else
                        let nextP = nextPlayer currActive pList
                        let valid = validActionsFor nextP currBoard currPlayers
                        if not valid.IsEmpty then
                            Playing
                                { Players = currPlayers
                                  Active = nextP
                                  Board = currBoard
                                  Tiles = currBoneyard }
                        else
                            match currBoneyard with
                            | drawn :: restBoneyard ->
                                let updatedPState = currPlayers.[nextP]
                                let updatedPlayers = Map.add nextP { updatedPState with Tiles = drawn :: updatedPState.Tiles } currPlayers
                                findNextActive restBoneyard currBoard updatedPlayers nextP checkedCount
                            | [] ->
                                findNextActive currBoneyard currBoard currPlayers nextP (checkedCount + 1)

                findNextActive playing.Tiles newBoard playersWithPlayedTile player 0
        | _ -> failwithf "Unexpected event %A in state %A" event state

type Impl() =
    interface Rules<State, Action> with
        member _.start players =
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

        member _.actions state =
            match state with
            | Waiting _ -> [ StartGame ]
            | Starting _ -> []
            | Playing playing ->
                validActionsFor playing.Active playing.Board playing.Players
            | Finished -> []

        member _.play action state =
            match state |> decide action with
            | Error _ -> Error "Invalid action"
            | Ok events -> Ok((state, events) ||> List.fold evolve)
