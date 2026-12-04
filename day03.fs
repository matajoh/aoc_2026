module Day03

open System.IO
open Extensions

type Square = (Position * Position * Position * Position)

let countSquares trees count (p0, p1) =
    let diff = {Row = p1.Column - p0.Column; Column = p0.Row - p1.Row}
    if diff.Row <= 0 then
        count
    else
        if Set.contains (p0 + diff) trees && Set.contains (p1 + diff) trees then
            count + 1
        else
            count

let part1 trees =
    let treeSet = Set.ofList trees

    trees
    |> List.groupBy Position.row
    |> List.map snd
    |> List.map List.selfPairs
    |> List.map (Seq.fold (countSquares treeSet) 0)
    |> List.sum


let part2 trees =
    let treeSet = Set.ofList trees
    trees |> List.selfPairs |> Seq.fold (countSquares treeSet) 0


let run =
    printfn "== Day 03 =="

    let trees =
        File.ReadLines "inputs/day03.txt"
        |> Seq.toList
        |> List.toGrid
        |> Grid.filter (set [ '#' ])
        |> Grid.keys

    printfn "Part 1: %d" (part1 trees)
    printfn "Part 2: %d" (part2 trees)
    printfn ""
