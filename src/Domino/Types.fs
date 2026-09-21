namespace Domino

module List =
    let removeFirst value list =
        let rec loop acc =
            function
            | [] -> List.rev acc
            | x :: xs when value = x -> List.rev acc @ xs
            | x :: xs -> loop (x :: acc) xs

        list |> loop []

type Tile = Tile of int * int

module Tile =
    let values (Tile(x, y)) = [ x; y ]

type Tree =
    | Empty
    | Node of Tile * Edge list

and Edge = int * Tree

module Tree =
    let empty values =
        values |> List.map (fun value -> value, Empty)



type Player = { Id: int; Name: string }

type PlayerState = { Tiles: Tile list; Score: int }
