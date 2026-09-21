open Domino
open Domino.SimpleRules

let players = [ { Id = 0; Name = "Player #0" }; { Id = 1; Name = "Player #1" } ]
let rules = SimpleRules.rules

let tilePipSum (Tile(x, y)) = x + y

let actionScore action (state: Playing) =
    let activePlayer = state.ActivePlayer

    match rules.play action (Playing state) with
    | Ok(Playing nextState) ->
        let nextActiveScore =
            nextState.Players
            |> List.find (fun (p, _) -> p = activePlayer)
            |> snd
            |> fun ps -> ps.Score

        let currentScore =
            state.Players
            |> List.find (fun (p, _) -> p = activePlayer)
            |> snd
            |> fun ps -> ps.Score

        nextActiveScore - currentScore
    | Ok Finished ->
        let roundScore =
            state.Players.Tail
            |> List.collect (fun (_, ps) -> ps.Tiles)
            |> List.sumBy tilePipSum

        roundScore
    | Ok(Waiting _)
    | Error _ -> 0

let printBoardAndScores (state: Playing) =
    printfn "%A" state.Board
    printfn ""

    state.Players
    |> List.iter (fun (player, ps) ->
        let tiles =
            ps.Tiles
            |> List.sortByDescending weight
            |> List.map (function
                | Tile(x, y) -> sprintf "[%d %d] " x y)
            |> System.String.Concat

        printfn "[%03d] %s %s" ps.Score player.Name tiles)

    printfn ""

let rec prompt (state: Playing) =
    let activePlayer = state.ActivePlayer
    let actions = state |> Playing |> rules.actions

    actions
    |> List.indexed
    |> List.iter (fun (index, action) ->
        let score = actionScore action state
        printfn "[%d] [%02d] %A" index score action)

    printf "%s Action: " activePlayer.Name

    match System.Console.ReadLine() |> System.Int32.TryParse with
    | true, c when c >= 0 && c < actions.Length -> actions |> List.item c
    | _ -> prompt state

let rec run state =
    printBoardAndScores state

    let action = prompt state

    match state |> Playing |> rules.play action with
    | Error err ->
        printfn "Error: %A" err
        run state
    | Ok state' ->
        match state' with
        | Playing playing' -> run playing'
        | Finished ->
            let activePlayer = state.ActivePlayer

            let finalScores =
                match rules.play action (Playing state) with
                | Ok Finished ->
                    let roundScore =
                        state.Players.Tail
                        |> List.collect (fun (_, ps) -> ps.Tiles)
                        |> List.sumBy tilePipSum

                    state.Players
                    |> List.map (fun (p, ps) ->
                        if p = activePlayer then
                            (p,
                             { ps with
                                 Score = ps.Score + roundScore
                             })
                        else
                            (p, ps))
                | _ -> state.Players

            printfn "\n=== GAME FINISHED ==="

            finalScores
            |> List.iter (fun (player, ps) -> printfn "[%03d] %s" ps.Score player.Name)

            let winner, winnerState = finalScores |> List.maxBy (fun (_, ps) -> ps.Score)

            printfn "\nWinner: %s with %d points!" winner.Name winnerState.Score
        | _ -> printfn "Unexpected state"

players
|> rules.start
|> function
    | Ok state ->
        match state with
        | Playing playing -> run playing
        | _ -> printfn "Unexpected state after starting game"
    | Error err -> printfn "Error: %A" err
