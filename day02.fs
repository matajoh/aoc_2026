module Day02

open System.IO


let from_char c =
    match c with
    | 'r' -> 0
    | 'o' -> 1
    | 'y' -> 2
    | 'g' -> 3
    | 'b' -> 4
    | 'v' -> 5
    | _ -> failwith "Invalid waypoint"


let diff a b =
    let result = b - a
    if result > 0 then result else 6 + result

let add_waypoint dist (a, b) = dist + diff a b

let part1 program =
    program |> List.pairwise |> List.fold add_waypoint (diff 0 (List.head program))


let part2 program =
    List.sortByDescending (diff 0) program |> part1


let run =
    printfn "== Day 02 =="

    let program = File.ReadAllText "inputs/day02.txt" |> Seq.map from_char |> Seq.toList

    printfn "Part 1: %d" (part1 program)
    printfn "Part 2: %d" (part2 program)
    printfn ""
