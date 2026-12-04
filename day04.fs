module Day04

open System.IO


type Index =
    | Wild
    | Fixed of char
    | Conflict


let testPattern length pattern valid (i, c) =
    if not valid || c = '?' then
        valid
    else
        let index = i % length

        match Array.get pattern index with
        | Wild ->
            Array.set pattern index (Fixed c)
            true
        | Fixed c' when c' <> c -> 
            Array.set pattern index Conflict
            false
        | _ -> valid


let validPatternLength target length =
    let pattern = Array.create length Wild
    target |> Seq.indexed |> Seq.fold (testPattern length pattern) true


let minimumPatternLength target =
    seq { 1 .. String.length target } |> Seq.find (validPatternLength target)


let part1 barCodes =
    barCodes |> List.map minimumPatternLength |> List.sum


let part2 barCodes =
    barCodes |> String.concat "" |> minimumPatternLength

let run =
    printfn "== Day 04 =="

    let barCodes =
        File.ReadAllLines "inputs/day04.txt"
        |> Seq.map (fun s -> s.TrimEnd())
        |> Seq.toList

    printfn "Part 1: %d" (part1 barCodes)
    printfn "Part 2: %d" (part2 barCodes)
    printfn ""
