open Domino
open Domino.SimpleRules

let players = [ { Id = 0; Name = "Player #0" }; { Id = 1; Name = "Player #1" } ]
let rules = SimpleRules.rules

let printBoardAndScores (state: Playing) =
    printfn "%A" state.Board
    printfn ""

    for player, ps in state.Players do
        let tiles =
            ps.Tiles
            |> List.sortByDescending Tile.weight
            |> List.map (fun (Tile(x, y)) -> sprintf "[%d %d] " x y)
            |> System.String.Concat

        printfn "[%03d] %s %s" ps.Score player.Name tiles

    printfn ""

let rec prompt (state: Playing) =
    let activePlayer = state.ActivePlayer
    let actions = Game.actions rules (Playing state)

    actions
    |> List.indexed
    |> List.iter (fun (index, action) ->
        let score =
            match action with
            | Play move -> actionScore move state
            | AddPlayer _
            | StartGame -> 0

        printfn "[%d] [%02d] %A" index score action)

    printf "%s Action: " activePlayer.Name

    match System.Console.ReadLine() with
    | null -> None
    | line ->
        match System.Int32.TryParse(line) with
        | true, choice when choice >= 0 && choice < actions.Length -> Some(List.item choice actions)
        | _ -> prompt state

let rec run (state: Playing) =
    printBoardAndScores state

    match prompt state with
    | None -> printfn "\nInput closed. Exiting."
    | Some action ->
        match Game.play rules action (Playing state) with
        | Error err ->
            printfn "Error: %A" err
            run state
        | Ok(Playing nextState) -> run nextState
        | Ok(Finished result) ->
            printfn "\n=== GAME FINISHED ==="

            for player, score in result.Scores do
                printfn "[%03d] %s" score player.Name

            let winnerScore =
                result.Scores
                |> List.find (fun (p, _) -> p = result.Winner)
                |> snd

            printfn "\nWinner: %s with %d points!" result.Winner.Name winnerScore
        | Ok(Waiting _) -> printfn "Unexpected Waiting state"

match Game.start rules players with
| Ok(Playing playing) -> run playing
| Ok _ -> printfn "Unexpected state after starting game"
| Error err -> printfn "Error: %A" err
