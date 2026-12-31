module Domino.Tests.SimpleRules

open Xunit
open FsUnit.Xunit
open FsUnitTyped
open FsCheck.Xunit
open Domino
open Domino.SimpleRules

let players =
    [ 0..3 ]
    |> List.map (fun i ->
        {
            Id = i
            Name = sprintf "Player %d" (i + 1)
        })

let rules = SimpleRules.rules

let rec countBoardTiles =
    function
    | Empty -> 0
    | Node(_, edges) -> 1 + (edges |> List.sumBy (snd >> countBoardTiles))

module Board =
    open Domino.SimpleRules.Board

    module lead =
        [<Fact>]
        let ``when the tile is a double, it becomes the spinner`` () =
            let tile = Tile(0, 0)

            tile
            |> lead
            |> should equal (Node(tile, [ 0, Empty; 0, Empty; 0, Empty; 0, Empty ]))

        [<Fact>]
        let ``when the tile is not a double, it does not become the spinner`` () =
            let tile = Tile(0, 1)

            tile |> lead |> should equal (Node(tile, [ 0, Empty; 1, Empty ]))

    module attach =
        [<Fact>]
        let ``when the target does not exist in the tree, the tree is not modified`` () =
            let tile = Tile(0, 1)

            tile
            |> lead
            |> attach (Tile(0, 6)) (Tile(6, 6))
            |> should equal (Node(tile, [ 0, Empty; 1, Empty ]))

        [<Fact>]
        let ``when the tile can not be attached to the target, the tree is not modified`` () =
            let target = Tile(0, 1)
            let tile = Tile(6, 6)

            target
            |> lead
            |> attach tile target
            |> should equal (Node(target, [ 0, Empty; 1, Empty ]))

        [<Fact>]
        let ``when the first double is attached, it becomes the spinner`` () =
            let tile = Tile(0, 0)
            let target = Tile(0, 1)

            target
            |> lead
            |> attach tile target
            |> should equal (Node(target, [ 0, Node(tile, [ 0, Empty; 0, Empty; 0, Empty ]); 1, Empty ]))

        [<Fact>]
        let ``each value of a node can only have one child attached`` () =
            let target = Tile(0, 1)
            let tile = Tile(0, 2)

            target
            |> lead
            |> attach tile target
            |> attach (Tile(0, 3)) target
            |> should equal (Node(target, [ 0, Node(tile, [ 2, Empty ]); 1, Empty ]))

        [<Fact>]
        let ``no more than 2 tiles can be attached to a node`` () =
            let target = Tile(0, 1)

            target
            |> lead
            |> attach (Tile(0, 2)) target
            |> attach (Tile(1, 2)) target
            |> attach (Tile(1, 3)) target
            |> should equal (Node(target, [ 1, Node(Tile(1, 2), [ 2, Empty ]); 0, Node(Tile(0, 2), [ 2, Empty ]) ]))

        [<Fact>]
        let ``no more than 4 tiles can be attached to the spinner`` () =
            let target = Tile(0, 0)

            target
            |> lead
            |> attach (Tile(0, 1)) target
            |> attach (Tile(0, 2)) target
            |> attach (Tile(0, 3)) target
            |> attach (Tile(0, 4)) target
            |> attach (Tile(0, 5)) target
            |> should
                equal
                (Node(
                    target,
                    [ 0, Node(Tile(0, 4), [ 4, Empty ])
                      0, Node(Tile(0, 3), [ 3, Empty ])
                      0, Node(Tile(0, 2), [ 2, Empty ])
                      0, Node(Tile(0, 1), [ 1, Empty ]) ]
                ))

    module score =
        [<Fact>]
        let ``when no tiles have been played, the score is 0`` () = Empty |> score |> should equal 0

        [<Fact>]
        let ``when the first tile played is a double 5, the score is 10`` () =
            Tile(5, 5) |> lead |> score |> should equal 10

        [<Fact>]
        let ``when the spinner is played first, it is counted correctly`` () =
            let tile = Tile(6, 6)

            [ attach (Tile(3, 6)) tile; attach (Tile(2, 6)) tile; attach (Tile(5, 6)) tile ]
            |> List.scan (fun tree fn -> fn tree) (tile |> lead)
            |> List.map score
            |> should equal [ 0; 15; 5; 10 ]

        [<Fact>]
        let ``when the spinner is not played first, it is counted correctly`` () =
            let tile = Tile(3, 6)

            [ attach (Tile(6, 6)) tile
              attach (Tile(2, 6)) (Tile(6, 6))
              attach (Tile(5, 6)) (Tile(6, 6)) ]
            |> List.scan (fun tree fn -> fn tree) (tile |> lead)
            |> List.map score
            |> should equal [ 0; 15; 5; 10 ]

        [<Fact>]
        let ``sequence 1 is scored correctly`` () =
            let tile = Tile(3, 6)

            [ attach (Tile(6, 6)) tile
              attach (Tile(3, 4)) tile
              attach (Tile(4, 4)) (Tile(3, 4)) ]
            |> List.scan (fun board fn -> fn board) (tile |> lead)
            |> List.map score
            |> should equal [ 0; 15; 0; 20 ]

        [<Fact>]
        let ``sequence 2 is scored correctly`` () =
            let tile = Tile(1, 4)

            [ attach (Tile(1, 1)) tile
              attach (Tile(4, 4)) tile
              attach (Tile(3, 4)) (Tile(4, 4))
              attach (Tile(1, 2)) (Tile(1, 1))
              attach (Tile(1, 5)) (Tile(1, 1))
              attach (Tile(5, 5)) (Tile(1, 5))
              attach (Tile(0, 5)) (Tile(5, 5))
              attach (Tile(1, 3)) (Tile(1, 1)) ]
            |> List.scan (fun board fn -> fn board) (tile |> lead)
            |> List.map score
            |> should equal [ 5; 0; 10; 5; 5; 10; 15; 5; 0 ]

[<Fact>]
let ``playing tile (5, 5) should score 10 points`` () =
    let initState =
        let players = players |> List.take 2
        let p1 = players.[0]

        let remainingTiles =
            tiles |> Set.remove (Tile(5, 5)) |> Set.toList

        let hands, boneyard = remainingTiles |> deal players

        let playerStates =
            players
            |> List.map (fun p ->
                let hand =
                    if p = p1 then
                        Tile(5, 5) :: List.tail hands.[p]
                    else
                        hands.[p]

                p, { Tiles = hand; Score = 0 })

        Playing
            {
                Players = playerStates
                Board = Empty
                Tiles = List.head hands.[p1] :: boneyard
            }

    let result = initState |> rules.play (Lead(Tile(5, 5)))

    match result with
    | Ok(Playing s) ->
        let playerState =
            s.Players |> List.find (fun (p, _) -> p = (players |> List.head)) |> snd

        playerState.Score |> should equal 10
    | _ -> failwith "Expected Playing state"

[<Fact>]
let ``tile set should contain 28 tiles`` () = tiles |> Set.count |> shouldEqual 28

type ``tile weight``() =
    [<Fact>]
    let ``should be unique for each tile`` () =
        tiles
        |> Set.toList
        |> List.distinctBy weight
        |> List.length
        |> shouldEqual tiles.Count

    [<Fact>]
    let ``should rank higher doubles higher`` () =
        let tile1 = Tile(6, 6) |> weight
        let tile2 = Tile(5, 5) |> weight

        tile1 |> shouldBeGreaterThan tile2

    [<Fact>]
    let ``should rank doubles higher than non doubles`` () =
        let weight1 = Tile(0, 0) |> weight
        let weight2 = Tile(5, 6) |> weight

        weight1 |> shouldBeGreaterThan weight2

[<Fact>]
let ``start should return InvalidPlayerCount for invalid player count`` () =
    [ { Id = 0; Name = "Player 1" } ]
    |> rules.start
    |> shouldEqual (Error(InvalidPlayerCount 1))

[<Fact>]
let ``start should return DuplicatePlayerId when player IDs collide`` () =
    [ { Id = 1; Name = "A" }; { Id = 1; Name = "B" } ]
    |> rules.start
    |> shouldEqual (Error(DuplicatePlayerId 1))

type ``start initial state``() =
    let playerCount = 2
    let result = players |> List.take playerCount |> rules.start

    let state =
        match result with
        | Ok(Playing s) -> s
        | Ok _ -> failwith "Expected Playing state"
        | Error err -> failwithf "Expected Ok but got Error: %A" err

    [<Fact>]
    let ``should be Ok`` () = result |> Result.isOk |> should be True

    [<Fact>]
    let ``should add each player`` () =
        state.Players |> List.length |> shouldEqual playerCount

    [<Fact>]
    let ``should give each player 7 tiles`` () =
        state.Players
        |> List.forall (fun (_, playerState) -> playerState.Tiles.Length = 7)
        |> should be True

    [<Fact>]
    let ``should start with an Empty board`` () = state.Board |> shouldEqual Empty

    [<Fact>]
    let ``should set the Active player based on the tile with the highest weight`` () =
        let _, activePs = state.Players.Head
        let maxWeight = activePs.Tiles |> List.map weight |> List.max

        state.Players
        |> List.collect (fun (_, ps) -> ps.Tiles)
        |> List.forall (fun tile -> tile |> weight <= maxWeight)
        |> should be True

    [<Fact>]
    let ``should have 14 remaining tiles`` () =
        state.Tiles |> List.length |> should equal 14

type SequenceTest(output: ITestOutputHelper) =
    let initState =
        let players = players |> List.take 2

        let hands, boneyard =
            tiles |> Set.toList |> List.sortByDescending weight |> deal players

        let playerStates =
            hands
            |> Map.toList
            |> List.map (fun (p, tiles) -> p, { Tiles = tiles; Score = 0 })

        Playing
            {
                Players = playerStates
                Board = Empty
                Tiles = boneyard
            }

    let actions = [ Lead(Tile(6, 6)); Attach(Tile(5, 6), Tile(6, 6)) ]

    let states =
        actions
        |> List.scan (fun state action -> state |> rules.play action |> Result.defaultValue state) initState

    [<Fact>]
    member _.``state 1: Lead(Tile(6, 6))``() =
        let state =
            match states |> List.item 1 with
            | Playing s -> s
            | _ -> failwith "Expected Playing"

        state.Board
        |> shouldEqual (Node(Tile(6, 6), [ 6, Empty; 6, Empty; 6, Empty; 6, Empty ]))

        state.Players
        |> List.find (fun (p, _) -> p = players.[0])
        |> snd
        |> fun ps -> ps.Tiles |> List.exists (fun tile -> tile = Tile(6, 6)) |> should be False

        state.Players |> List.head |> fst |> shouldEqual (players |> List.item 1)

    [<Fact>]
    member _.``state 2: Attach(Tile(5, 6), Tile(6, 6))``() =
        let state =
            match states |> List.item 2 with
            | Playing s -> s
            | _ -> failwith "Expected Playing"

        output.WriteLine $"%A{state.Board}"

        state.Board
        |> shouldEqual (Node(Tile(6, 6), [ 6, Node(Tile(5, 6), [ 5, Empty ]); 6, Empty; 6, Empty; 6, Empty ]))

[<Fact>]
let ``actionScore matches actual score delta including domino bonus`` () =
    let p1 = players.[0]
    let p2 = players.[1]

    let playing =
        {
            Players =
                [
                    p1, { Tiles = [ Tile(5, 5) ]; Score = 10 }
                    p2, { Tiles = [ Tile(2, 3); Tile(1, 4) ]; Score = 0 }
                ]
            Board = Empty
            Tiles = []
        }

    let preview = actionScore (Lead(Tile(5, 5))) playing
    // 10 from (5,5) + 10 from p2's remaining pips (2+3+1+4)
    preview |> should equal 20

    match rules.play (Lead(Tile(5, 5))) (Playing playing) with
    | Ok(Playing nextState) ->
        let p1Score = nextState.Players |> List.find (fun (p, _) -> p = p1) |> snd |> fun ps -> ps.Score
        (p1Score - 10) |> should equal preview
    | other -> failwithf "Unexpected state: %A" other

[<Fact>]
let ``player draws from boneyard when unable to play and emits TileDrawn events`` () =
    let p1 = players.[0]
    let p2 = players.[1]

    let playing =
        {
            Players =
                [
                    p1, { Tiles = [ Tile(6, 6); Tile(0, 0) ]; Score = 0 }
                    p2, { Tiles = [ Tile(1, 2) ]; Score = 0 }
                ]
            Board = Empty
            Tiles = [ Tile(3, 4); Tile(5, 6) ]
        }

    match decide (Lead(Tile(6, 6))) (Playing playing) with
    | Ok events ->
        events
        |> shouldEqual
            [
                TilePlayed(p1, Lead(Tile(6, 6)), 0)
                TileDrawn(p2, Tile(3, 4))
                TileDrawn(p2, Tile(5, 6))
            ]
    | Error err -> failwithf "Unexpected error: %A" err

[<Fact>]
let ``when a tile play leaves all other players with no valid moves and empty boneyard, round ends due to block`` () =
    let p1 = players.[0]
    let p2 = players.[1]

    let playerStates =
        [
            p1, { Tiles = [ Tile(6, 6) ]; Score = 0 }
            p2, { Tiles = [ Tile(0, 1) ]; Score = 0 }
        ]

    let initState =
        Playing
            {
                Players = playerStates
                Board = Empty
                Tiles = []
            }

    let result = initState |> rules.play (Lead(Tile(6, 6)))

    match result with
    | Ok(Playing nextState) ->
        let p1State = nextState.Players |> List.find (fun (p, _) -> p = p1) |> snd
        p1State.Score |> should equal 1
        nextState.Board |> shouldEqual Empty
    | other -> failwithf "Expected Playing state after block, got %A" other

[<Theory>]
[<InlineData(2)>]
[<InlineData(3)>]
[<InlineData(4)>]
let ``playing a game to completion with N players results in a Finished state`` (playerCount: int) =
    let gamePlayers = players |> List.take playerCount
    let startResult = gamePlayers |> rules.start
    startResult |> Result.isOk |> should be True

    let rnd = System.Random(42)

    let rec playGame state =
        match state with
        | Finished result -> result
        | Playing pState ->
            let acts = rules.actions (Playing pState)
            acts.IsEmpty |> should be False
            let chosenAction = acts.[rnd.Next(acts.Length)]

            match rules.play chosenAction (Playing pState) with
            | Ok nextState -> playGame nextState
            | Error err -> failwithf "Action %A failed with %A" chosenAction err
        | _ -> failwith "Unexpected state"

    let result =
        match startResult with
        | Ok initialState -> playGame initialState
        | Error err -> failwithf "Failed to start: %A" err

    result.Scores
    |> List.find (fun (p, _) -> p = result.Winner)
    |> snd
    |> should (be greaterThanOrEqualTo) winningScore

[<Property(MaxTest = 30)>]
let ``Property: full game preserves 28 tiles at every step and terminates with a winner`` (seed: int) (playerCountRaw: int) =
    let playerCount = 2 + (abs playerCountRaw % 3)
    let gamePlayers = players |> List.take playerCount
    let rnd = System.Random(seed)
    let deterministicShuffle xs = List.sortBy (fun _ -> rnd.Next()) xs

    let startEvents =
        match decideWith deterministicShuffle StartGame (Waiting gamePlayers) with
        | Ok evs -> evs
        | Error err -> failwithf "StartGame failed: %A" err

    let initState = (Waiting gamePlayers, startEvents) ||> List.fold evolve

    let rec loop state recordedEvents =
        match state with
        | Finished result ->
            let replayed = (Waiting gamePlayers, List.rev recordedEvents) ||> List.fold evolve
            let winnerScore = result.Scores |> List.find (fun (p, _) -> p = result.Winner) |> snd
            replayed = state && winnerScore >= winningScore
        | Playing pState ->
            let handTileCount = pState.Players |> List.sumBy (fun (_, ps) -> ps.Tiles.Length)
            let boneyardCount = pState.Tiles.Length
            let boardCount = countBoardTiles pState.Board
            if handTileCount + boneyardCount + boardCount <> 28 then
                false
            else
                let acts = rules.actions (Playing pState)
                let chosenAction = acts.[rnd.Next(acts.Length)]

                match decideWith deterministicShuffle chosenAction state with
                | Ok evs ->
                    let nextState = (state, evs) ||> List.fold evolve
                    loop nextState (List.rev evs @ recordedEvents)
                | Error _ -> false
        | Waiting _ -> false

    loop initState (List.rev startEvents)
