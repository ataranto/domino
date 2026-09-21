module Domino.Tests.SimpleRules

open Xunit
open FsUnit.Xunit
open Domino
open Domino.SimpleRules

let players =
    [ 0..3 ]
    |> List.map (fun i ->
        {
            Id = i
            Name = sprintf "Player %d" (i + 1)
        })

let createState playerStates board tiles =
    Playing
        {
            Players = playerStates
            Board = board
            Tiles = tiles
        }

let executeAction action state =
    match rules.play action state with
    | Ok newState -> newState
    | Error err -> failwithf "Action %A failed with error %A" action err

[<Fact>]
let ``player leads with (5, 5) tile and scores 10 points`` () =
    let players = players |> List.take 2

    let p1Tiles =
        [
            Tile(5, 5)
            Tile(0, 0)
            Tile(0, 1)
            Tile(0, 2)
            Tile(0, 3)
            Tile(0, 4)
            Tile(0, 5)
        ]

    let p2Tiles =
        [
            Tile(1, 1)
            Tile(1, 2)
            Tile(1, 3)
            Tile(1, 4)
            Tile(1, 5)
            Tile(2, 2)
            Tile(2, 3)
        ]

    let boneyard = tiles |> Set.toList |> List.except (p1Tiles @ p2Tiles)

    let playerStates =
        [ p1Tiles; p2Tiles ]
        |> List.zip players
        |> List.map (fun (p, t) -> p, { Tiles = t; Score = 0 })

    let initState = createState playerStates Empty boneyard

    let nextState = executeAction (Lead(Tile(5, 5))) initState

    match nextState with
    | Playing s ->
        let p1State =
            s.Players |> List.find (fun (p, _) -> p = (players |> List.head)) |> snd

        p1State.Score |> should equal 10
        p1State.Tiles |> List.contains (Tile(5, 5)) |> should be False
        s.Players |> List.head |> fst |> should equal (players |> List.item 1)
    | _ -> failwith "Expected Playing state"
