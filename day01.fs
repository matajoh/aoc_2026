module Day01

open System.IO

let mul3 sortBy crates =
    crates |> sortBy snd |> List.map fst |> List.take 3 |> List.fold (*) 1

let part1 = mul3 List.sortByDescending

let part2 = mul3 List.sortBy

let run =
    printfn "== Day 01 =="

    let crates =
        File.ReadLines "inputs/day01.txt" |> Seq.map int |> Seq.countBy id |> Seq.toList

    printfn "Part 1: %d" (part1 crates)
    printfn "Part 2: %d" (part2 crates)
    printfn ""
