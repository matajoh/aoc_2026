module Day12

open Extensions
open Algorithms
open System.IO
open System.Collections.Generic

type room =
    {
        Name: char
        Size: int
        Recursive: char array2d
        Mundane: int64 array2d
    }

let doorsForSize size =
    [
        North, Position.create 0 (size / 2)
        East, Position.create (size / 2) (size - 1)
        South, Position.create (size - 1) (size / 2)
        West, Position.create (size / 2) 0
    ]

let computeMundane grid =
    let size = Grid.rows grid
    let doors = doorsForSize size |> List.map snd

    let neighbors p =
        Position.neighbors4 p |> Seq.filter (fun p -> Grid.contains p grid)

    let weight _ _ = 1
    let goal _ = false
    let dijkstra = Dijkstra.create neighbors weight goal
    let mundane = Array2D.create 4 4 -1L

    for i in 0..2 do
        let distances = Dijkstra.computeDistances doors[i] dijkstra

        for j in i + 1 .. 3 do
            match Map.tryFind doors[j] distances with
            | None -> ()
            | Some d ->
                Array2D.set mundane i j d
                Array2D.set mundane j i d

    mundane

let parseRooms lines =
    let rec f rooms (remaining: string list) =
        let size = String.length remaining[2]
        let name = remaining[0][6]
        let recursive = Array2D.create size size '.'

        for r in 0 .. size - 1 do
            remaining[2 + r] |> Seq.iteri (fun c x -> recursive[r, c] <- x)

        let mundane =
            remaining[size + 3 .. 2 * size + 2]
            |> List.toGrid
            |> Grid.filterOut (Set.singleton '#')
            |> computeMundane

        let room =
            {
                Name = name
                Size = size
                Recursive = recursive
                Mundane = mundane
            }

        if List.length remaining = 2 * size + 3 then
            Map.ofList ((name, room) :: rooms)
        else
            f ((name, room) :: rooms) (List.skip (2 * size + 5) remaining)

    f [] lines


let recursiveCosts level room cost =
    let neighbors (d0, p0) =
        seq {
            // moving to adjacent room
            let p1 = Direction.move 1 p0 d0

            if p1.Row >= 0 && p1.Row < room.Size && p1.Column >= 0 && p1.Column < room.Size then
                yield Direction.opposite d0, p1
            // moving within the room
            let n = room.Recursive[Position.row p0, Position.column p0]

            for d1 in Direction.Values do
                if d0 <> d1 && Option.isSome (cost (level - 1) n d0 d1) then
                    yield d1, p0
        }

    let weight (d0, p0) (d1, p1) =
        if p0 = p1 then
            let n = room.Recursive[Position.row p0, Position.column p0]
            cost (level - 1) n d0 d1 |> Option.get
        else
            assert (d0 = Direction.opposite d1)
            assert (p1 = Direction.move 1 p0 d0)
            1L

    let isGoal _ = false

    let dijkstra = Dijkstra.create neighbors weight isGoal
    let recursive = Array2D.create 4 4 -1L
    let doors = doorsForSize room.Size

    for i in 0..2 do
        let distances = Dijkstra.computeDistances doors[i] dijkstra

        for j in i + 1 .. 3 do
            match Map.tryFind doors[j] distances with
            | None -> ()
            | Some d ->
                Array2D.set recursive i j d
                Array2D.set recursive j i d

    recursive

let costOfPath rooms =
    let cache = new Dictionary<int * char, int64 array2d>()

    for room in Map.values rooms do
        cache.Add((0, room.Name), room.Mundane)

    let rec f level n d0 d1 =
        let key = level, n
        let i, j = Direction.index d0, Direction.index d1

        if cache.ContainsKey key then
            match Array2D.get cache[key] i j with
            | -1L -> None
            | d -> Some d
        else
            let room = Map.find n rooms

            let cost =
                if d0 = d1 then
                    -1L
                else
                    let recursive = recursiveCosts level room f
                    cache.Add(key, recursive)
                    Array2D.get recursive i j

            if cost = -1L then None else Some cost

    f

let part1 rooms =
    costOfPath rooms 9 'T' West East |> Option.get

let run =
    printfn "== Day 12 =="

    let rooms = File.ReadLines "inputs/day12.txt" |> Seq.toList |> parseRooms

    printfn "Part 1: %d" (part1 rooms)
    printfn "Part 2: Merry Christmas!"
    printfn ""
