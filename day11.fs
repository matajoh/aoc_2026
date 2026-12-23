module Day11

open System.Text.RegularExpressions
open System.IO

let pattern =
    @"acc = (?:acc \+ (\-?\d+)|(\-?\d+) \- acc)(?: if acc ([><]) (\-?\d+))?"

type operation =
    | Add of int64
    | Subtract of int64

type conditional =
    | Always
    | GreaterThan of int64
    | LessThan of int64

let parseInstruction line =
    let result = Regex.Match(line, pattern)
    let values = result.Groups |> Seq.skip 1 |> Seq.map (fun g -> g.Value) |> Seq.toList

    match values with
    | [ add; ""; ""; "" ] -> Add(int64 add), Always
    | [ add; ""; "<"; value ] -> Add(int64 add), LessThan(int64 value)
    | [ add; ""; ">"; value ] -> Add(int64 add), GreaterThan(int64 value)
    | [ ""; subtract; ""; "" ] -> Subtract(int64 subtract), Always
    | [ ""; subtract; "<"; value ] -> Subtract(int64 subtract), LessThan(int64 value)
    | [ ""; subtract; ">"; value ] -> Subtract(int64 subtract), GreaterThan(int64 value)
    | _ -> failwith "Invalid instruction"

let apply acc op =
    match op with
    | Add x -> acc + x
    | Subtract x -> x - acc

let execute acc instruction =
    match instruction with
    | op, Always -> apply acc op
    | op, GreaterThan y when acc > y -> apply acc op
    | op, LessThan y when acc < y -> apply acc op
    | _ -> acc

let part1 = List.fold execute 2026L

module Range =
    type t = { Min: int64; Max: int64 }

    let singleton value = { Min = value; Max = value }

    let clipMin x t = { t with Min = max t.Min x }

    let clipMax x t = { t with Max = min t.Max x }

    let isValid t = t.Min <= t.Max

    let invert op t =
        match op with
        | Add x -> { Min = t.Min - x; Max = t.Max - x }
        | Subtract x -> { Min = x - t.Max; Max = x - t.Min }

    let merge ranges r =
        match ranges with
        | h :: rs when h.Max >= r.Min || h.Max + 1L = r.Min -> { h with Max = max h.Max r.Max } :: rs
        | _ -> r :: ranges

    let count t = t.Max - t.Min + 1L

let findInputs instruction r =
    match instruction with
    | op, Always -> [ Range.invert op r ]
    | op, GreaterThan y -> List.filter Range.isValid [ Range.clipMax y r; Range.invert op r |> Range.clipMin (y + 1L) ]
    | op, LessThan y -> List.filter Range.isValid [ Range.clipMin y r; Range.invert op r |> Range.clipMax (y - 1L) ]

let foldRangeInputs ranges instruction =
    ranges
    |> List.collect (findInputs instruction)
    |> List.sort
    |> List.fold Range.merge []

let part2 instructions =
    instructions
    |> List.rev
    |> List.fold foldRangeInputs [ Range.singleton 2026L ]
    |> List.sumBy Range.count


let run =
    printfn "== Day 11 =="

    let instructions =
        File.ReadLines "inputs/day11.txt" |> Seq.map parseInstruction |> Seq.toList

    printfn "Part 1: %d" (part1 instructions)
    printfn "Part 2: %d" (part2 instructions)
    printfn ""
