module Day10

open Extensions
open System.IO
open Algorithms
open System.Collections.Generic

type tile =
    | Crystal
    | Path
    | Shelter
    | Start

let tileOfChar =
    function
    | '#' -> Crystal
    | '.' -> Path
    | 'S' -> Shelter
    | '@' -> Start
    | _ -> failwith "Invalid character"

type Region =
    {
        Tiles: Grid.t<tile>
        Robots: Position.t list
        Shelters: Position.t list
    }

let parseRegions path =
    let toGrid lines =
        let tiles =
            lines
            |> List.rev
            |> List.map (fun line -> line |> Seq.map tileOfChar |> Seq.toList)
            |> List.toGrid
            |> Grid.filterOut (Set.singleton Crystal)

        {
            Tiles = tiles
            Robots = Grid.findValue Start tiles
            Shelters = Grid.findValue Shelter tiles
        }

    let rec f regions region lines =
        match lines with
        | [] -> toGrid region :: regions
        | "" :: xs -> f (toGrid region :: regions) [] xs
        | x :: xs -> f regions (x :: region) xs

    File.ReadLines path |> Seq.toList |> f [] [] |> List.rev

let regionMove region =
    let cache = new Dictionary<Direction, Position.t array2d>()

    let rows = Grid.rows region.Tiles
    let columns = Grid.columns region.Tiles

    for d in Direction.Values do
        let moves = Array2D.create rows columns (Position.create -1 -1)

        Array2D.rowColumnIndices moves
        |> Seq.iter (fun (r, c) ->
            let p = Position.create r c
            let p' = Direction.move 1 p d

            if Grid.contains p' region.Tiles then
                Array2D.set moves r c p'
            else
                Array2D.set moves r c p)

        cache.Add(d, moves)

    let f p d = Array2D.getPos cache[d] p
    f

let mazeDistance region =
    let cache = new Dictionary<Position.t, int array2d>()
    let move = regionMove region

    let rec bfs distances distance frontier =
        if List.isEmpty frontier then
            ()
        else
            frontier
            |> List.collect (fun p ->
                let d = Array2D.getPos distances p

                if d < 0 || distance < d then
                    Array2D.setPos distances p distance
                    Direction.Values |> List.map (move p)
                else
                    [])
            |> bfs distances (distance + 1)

    let rows = Grid.rows region.Tiles
    let columns = Grid.columns region.Tiles

    for shelter in region.Shelters do
        let distances = Array2D.create rows columns -1
        bfs distances 0 [ shelter ]
        cache.Add(shelter, distances)

    let f a b = Array2D.getPos cache[b] a

    f

let findMinInstructionsPerRobot region =
    let numInstructions = mazeDistance region

    List.zip region.Robots region.Shelters
    |> List.map (fun (robot, shelter) -> robot, numInstructions robot shelter)
    |> Map.ofList


let numInstructions region =
    region
    |> findMinInstructionsPerRobot
    |> Map.values
    |> Seq.fold (fun acc i -> acc + int64 i) 0L


let part1 regions =
    regions |> List.map numInstructions |> List.fold (*) 1L


let findMinBroadcastInstructions region =
    let numInstructions = mazeDistance region
    let move = regionMove region

    let moveAll robots d = robots |> List.map (fun p -> move p d)

    let distance _ _ = 1

    let heuristic robots =
        List.fold2 (fun acc robot shelter -> max acc (numInstructions robot shelter)) 0 robots region.Shelters

    let neighbors robots =
        Direction.Values |> Seq.map (moveAll robots)

    let goal robots = robots = region.Shelters

    AStar.create distance heuristic neighbors goal
    |> AStar.findMinCost region.Robots

let part2 regions =
    regions
    |> Array.ofSeq
    |> Array.Parallel.map findMinBroadcastInstructions
    |> Seq.fold (fun acc i -> acc * int64 i) 1L

let run =
    printfn "== Day 10 =="

    let regions = parseRegions "inputs/day10.txt"
    printfn "Part 1: %d" (part1 regions)
    printfn "Part 2: %d" (part2 regions)
    printfn ""
