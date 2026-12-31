module Domino.Tests.SimpleRules

open Xunit
open FsUnitTyped
open FsCheck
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
            |> shouldEqual (Node(tile, [ 0, Empty; 0, Empty; 0, Empty; 0, Empty ]))

        [<Fact>]
        let ``when the tile is not a double, it does not become the spinner`` () =
            let tile = Tile(0, 1)

            tile |> lead |> shouldEqual (Node(tile, [ 0, Empty; 1, Empty ]))

    module attach =
        [<Fact>]
        let ``when the first double is attached, it becomes the spinner`` () =
            let tile = Tile(0, 0)
            let target = Tile(0, 1)

            target
            |> lead
            |> attach tile target
            |> shouldEqual (Node(target, [ 0, Node(tile, [ 0, Empty; 0, Empty; 0, Empty ]); 1, Empty ]))

        [<Fact>]
        let ``each value of a node can only have one child attached`` () =
            let target = Tile(0, 1)
            let tile = Tile(0, 2)

            target
            |> lead
            |> attach tile target
            |> attach (Tile(0, 3)) target
            |> shouldEqual (Node(target, [ 0, Node(tile, [ 2, Empty ]); 1, Empty ]))

        [<Fact>]
        let ``no more than 2 tiles can be attached to a node`` () =
            let target = Tile(0, 1)

            target
            |> lead
            |> attach (Tile(0, 2)) target
            |> attach (Tile(1, 2)) target
            |> attach (Tile(1, 3)) target
            |> shouldEqual (Node(target, [ 1, Node(Tile(1, 2), [ 2, Empty ]); 0, Node(Tile(0, 2), [ 2, Empty ]) ]))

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
            |> shouldEqual (
                Node(
                    target,
                    [
                        0, Node(Tile(0, 4), [ 4, Empty ])
                        0, Node(Tile(0, 3), [ 3, Empty ])
                        0, Node(Tile(0, 2), [ 2, Empty ])
                        0, Node(Tile(0, 1), [ 1, Empty ])
                    ]
                )
            )

    module score =
        [<Fact>]
        let ``when no tiles have been played, the score is 0`` () = Empty |> score |> shouldEqual 0

        [<Fact>]
        let ``when the first tile played is a double 5, the score is 10`` () =
            Tile(5, 5) |> lead |> score |> shouldEqual 10

        [<Fact>]
        let ``when the spinner is played first, it is counted correctly`` () =
            let tile = Tile(6, 6)

            [ attach (Tile(3, 6)) tile; attach (Tile(2, 6)) tile; attach (Tile(5, 6)) tile ]
            |> List.scan (fun tree fn -> fn tree) (tile |> lead)
            |> List.map score
            |> shouldEqual [ 0; 15; 5; 10 ]

        [<Fact>]
        let ``when the spinner is not played first, it is counted correctly`` () =
            let tile = Tile(3, 6)

            [
                attach (Tile(6, 6)) tile
                attach (Tile(2, 6)) (Tile(6, 6))
                attach (Tile(5, 6)) (Tile(6, 6))
            ]
            |> List.scan (fun tree fn -> fn tree) (tile |> lead)
            |> List.map score
            |> shouldEqual [ 0; 15; 5; 10 ]

        [<Fact>]
        let ``sequence 1 is scored correctly`` () =
            let tile = Tile(3, 6)

            [
                attach (Tile(6, 6)) tile
                attach (Tile(3, 4)) tile
                attach (Tile(4, 4)) (Tile(3, 4))
            ]
            |> List.scan (fun board fn -> fn board) (tile |> lead)
            |> List.map score
            |> shouldEqual [ 0; 15; 0; 20 ]

        [<Fact>]
        let ``sequence 2 is scored correctly`` () =
            let tile = Tile(1, 4)

            [
                attach (Tile(1, 1)) tile
                attach (Tile(4, 4)) tile
                attach (Tile(3, 4)) (Tile(4, 4))
                attach (Tile(1, 2)) (Tile(1, 1))
                attach (Tile(1, 5)) (Tile(1, 1))
                attach (Tile(5, 5)) (Tile(1, 5))
                attach (Tile(0, 5)) (Tile(5, 5))
                attach (Tile(1, 3)) (Tile(1, 1))
            ]
            |> List.scan (fun board fn -> fn board) (tile |> lead)
            |> List.map score
            |> shouldEqual [ 5; 0; 10; 5; 5; 10; 15; 5; 0 ]

[<Fact>]
let ``tile set should contain 28 tiles`` () = tiles |> Set.count |> shouldEqual 28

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
    let ``should add each player`` () =
        state.Players |> List.length |> shouldEqual playerCount

    [<Fact>]
    let ``should give each player 7 tiles`` () =
        state.Players
        |> List.forall (fun (_, playerState) -> playerState.Tiles.Length = 7)
        |> shouldEqual true

    [<Fact>]
    let ``should start with an Empty board`` () = state.Board |> shouldEqual Empty

    [<Fact>]
    let ``should set the Active player based on the tile with the highest weight`` () =
        let _, activePs = state.Players.Head
        let maxWeight = activePs.Tiles |> List.map Tile.weight |> List.max

        state.Players
        |> List.collect (fun (_, ps) -> ps.Tiles)
        |> List.forall (fun tile -> tile |> Tile.weight <= maxWeight)
        |> shouldEqual true

    [<Fact>]
    let ``should have 14 remaining tiles`` () =
        state.Tiles |> List.length |> shouldEqual 14

[<Fact>]
let ``playing a tile removes it from the active player's hand and rotates turn`` () =
    let p1 = players.[0]
    let p2 = players.[1]

    let initState =
        Playing
            {
                Active =
                    p1,
                    {
                        Tiles = [ Tile(6, 6); Tile(0, 0) ]
                        Score = 0
                    }
                Others =
                    [
                        p2,
                        {
                            Tiles = [ Tile(5, 6); Tile(1, 2) ]
                            Score = 0
                        }
                    ]
                Board = Empty
                Tiles = []
            }

    match rules.play (Play(Lead(Tile(6, 6)))) initState with
    | Ok(Playing nextState) ->
        nextState.ActivePlayer |> shouldEqual p2
        let p1Ps = nextState.Players |> List.find (fun (p, _) -> p = p1) |> snd
        p1Ps.Tiles |> shouldEqual [ Tile(0, 0) ]
    | other -> failwithf "Expected Playing state, got %A" other

[<Fact>]
let ``actionScore matches actual score delta including domino bonus`` () =
    let p1 = players.[0]
    let p2 = players.[1]

    let playing =
        {
            Active = p1, { Tiles = [ Tile(5, 5) ]; Score = 10 }
            Others =
                [
                    p2,
                    {
                        Tiles = [ Tile(2, 3); Tile(1, 4) ]
                        Score = 0
                    }
                ]
            Board = Empty
            Tiles = []
        }

    let preview = actionScore (Lead(Tile(5, 5))) playing
    // 10 from (5,5) + 10 from p2's remaining pips (2+3+1+4)
    preview |> shouldEqual 20

    match rules.play (Play(Lead(Tile(5, 5)))) (Playing playing) with
    | Ok(Playing nextState) ->
        let p1Score =
            nextState.Players
            |> List.find (fun (p, _) -> p = p1)
            |> snd
            |> fun ps -> ps.Score

        (p1Score - 10) |> shouldEqual preview
    | other -> failwithf "Unexpected state: %A" other

[<Fact>]
let ``player draws from boneyard when unable to play and emits TileDrawn events`` () =
    let p1 = players.[0]
    let p2 = players.[1]

    let playing =
        {
            Active =
                p1,
                {
                    Tiles = [ Tile(6, 6); Tile(0, 0) ]
                    Score = 0
                }
            Others = [ p2, { Tiles = [ Tile(1, 2) ]; Score = 0 } ]
            Board = Empty
            Tiles = [ Tile(3, 4); Tile(5, 6) ]
        }

    match decide (Play(Lead(Tile(6, 6)))) (Playing playing) with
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

    let initState =
        Playing
            {
                Active = p1, { Tiles = [ Tile(6, 6) ]; Score = 0 }
                Others = [ p2, { Tiles = [ Tile(0, 1) ]; Score = 0 } ]
                Board = Empty
                Tiles = []
            }

    let result = initState |> rules.play (Play(Lead(Tile(6, 6))))

    match result with
    | Ok(Playing nextState) ->
        let p1State = nextState.Players |> List.find (fun (p, _) -> p = p1) |> snd
        // 1 remaining pip rounds to 0 in All Fives.
        p1State.Score |> shouldEqual 0
        nextState.Board |> shouldEqual Empty
    | other -> failwithf "Expected Playing state after block, got %A" other

[<Theory>]
[<InlineData(2)>]
[<InlineData(3)>]
[<InlineData(4)>]
let ``full game preserves 28 tiles at every step and terminates with a winner`` (playerCount: int) =
    let gamePlayers = players |> List.take playerCount

    let prop (seed: int) =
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

                let winnerScore =
                    result.Scores |> List.find (fun (p, _) -> p = result.Winner) |> snd

                let allMultiplesOfFive = result.Scores |> List.forall (fun (_, s) -> s % 5 = 0)
                replayed = state && winnerScore >= winningScore && allMultiplesOfFive
            | Playing pState ->
                let handTileCount = pState.Players |> List.sumBy (fun (_, ps) -> ps.Tiles.Length)
                let boneyardCount = pState.Tiles.Length
                let boardCount = countBoardTiles pState.Board

                let allMultiplesOfFive =
                    pState.Players |> List.forall (fun (_, ps) -> ps.Score % 5 = 0)

                if handTileCount + boneyardCount + boardCount <> 28 || not allMultiplesOfFive then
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

    Check.One(Config.QuickThrowOnFailure.WithMaxTest(10), prop)
