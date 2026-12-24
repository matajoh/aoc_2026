module Day03

open System.IO
open Extensions

let countSquares trees count (p0: Position.t, p1: Position.t) =
    let diff = Position.create (p1.Column - p0.Column) (p0.Row - p1.Row)

    if diff.Row <= 0 then
        count
    else
        match Array2D.tryGetPos trees (p0 + diff), Array2D.tryGetPos trees (p1 + diff) with
        | Some true, Some true -> count + 1
        | _ -> count

let part1 trees positions =
    positions
    |> List.groupBy Position.row
    |> List.map snd
    |> List.map List.selfPairs
    |> List.map (Seq.fold (countSquares trees) 0)
    |> List.sum


let part2 trees positions =
    positions |> List.selfPairs |> Seq.fold (countSquares trees) 0


let run =
    printfn "== Day 03 =="

    let trees =
        File.ReadLines "inputs/day03.txt"
        |> Seq.toList
        |> List.toArray false (fun c -> c = '#')

    let positions =
        trees
        |> Array2D.rowColumnIndices
        |> Seq.choose (fun (r, c) ->
            if Array2D.get trees r c then
                Some(Position.create r c)
            else
                None)
        |> Seq.toList

    printfn "Part 1: %d" (part1 trees positions)
    printfn "Part 2: %d" (part2 trees positions)
    printfn ""
