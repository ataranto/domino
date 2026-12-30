namespace Domino

module ListExtensions =
    /// Removes the first occurrence of `value` from `list`.
    let removeOne value list =
        let rec loop acc =
            function
            | [] -> List.rev acc
            | x :: xs when value = x -> List.rev acc @ xs
            | x :: xs -> loop (x :: acc) xs

        loop [] list

type Tile = Tile of int * int

module Tile =
    let values (Tile(x, y)) = [ x; y ]
    let pipSum (Tile(x, y)) = x + y
    let isDouble (Tile(x, y)) = x = y
    let weight (Tile(x, y)) = x = y, x + y, max x y

type Tree =
    | Empty
    | Node of Tile * Edge list

and Edge = int * Tree

module Tree =
    let empty values =
        values |> List.map (fun value -> value, Empty)

type Player = { Id: int; Name: string }

type PlayerState = { Tiles: Tile list; Score: int }
