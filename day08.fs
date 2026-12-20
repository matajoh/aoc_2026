module Day08

open System
open System.Text.RegularExpressions
open System.IO

let pattern = @"Seed: ([a-z]+)\r?\nPassword start: (\d+)\r?\nPassword length: (\d+)"

type Password =
    {
        Seed: string
        Start: int64
        Length: int64
    }

let parsePassword text =
    let result = Regex.Match(text, pattern)
    let values = result.Groups |> Seq.skip 1 |> Seq.map (fun g -> g.Value) |> Seq.toList

    match values with
    | [ seed; start; length ] ->
        {
            Seed = seed
            Start = int64 start
            Length = int64 length
        }
    | _ -> failwith "Parse error"

let part1 pw =
    let rec f step source =
        if List.length source |> int64 >= pw.Start + pw.Length then
            (new String(List.toArray source)).Substring(int pw.Start - 1, int pw.Length)
        else
            let tail = source |> List.skip (step - 1) |> List.take step |> List.rev
            f (step + 1) (source @ tail)

    f 0 (List.ofSeq pw.Seed)

let range_for_index seedLength index =
    let n = 1L + 8L * (index - seedLength)

    let rec isqrt guess =
        let next = (guess + n / guess) / 2L
        if next >= guess then guess else isqrt next

    let step = (1L + isqrt n) / 2L
    step, step * (step - 1L) / 2L + seedLength

let part2 pw =
    let baseIndex = pw.Start - 1L + 100_000_000_000_000L
    let seedLength = String.length pw.Seed |> int64

    let rec f (index: int64) =
        if index < seedLength then
            pw.Seed[int index]
        else
            let step, start = range_for_index seedLength index
            f (2L * step - 2L - index + start)

    [ 0L .. pw.Length - 1L ]
    |> List.map (fun i -> f (baseIndex + i))
    |> Array.ofList
    |> String


let run =
    printfn "== Day 08 =="

    let password = File.ReadAllText "inputs/day08.txt" |> parsePassword

    printfn "Part 1: %s" (part1 password)
    printfn "Part 2: %s" (part2 password)
    printfn ""
