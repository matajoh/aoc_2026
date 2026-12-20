module Day07

open System.Text.RegularExpressions
open Extensions
open System.IO
open Maths

let pattern =
    @"([A-Z]+) is at (\-?\d+),(\-?\d+)|([A-Z]+) is ([\+\-]\d+),([\+\-]\d+) from ([A-Z]+)|([A-Z]+) is between ([A-Z]+) and ([A-Z]+)"


type Relation =
    | Absolute of string * Position
    | Relative of string * Position * string
    | Between of string * string * string

let parseInstruction line =
    let result = Regex.Match(line, pattern)
    let values = result.Groups |> Seq.skip 1 |> Seq.map (fun g -> g.Value) |> Seq.toList

    match values with
    | [ name; r; c; ""; ""; ""; ""; ""; ""; "" ] -> [ name, Absolute(name, { Row = int r; Column = int c }) ]
    | [ ""; ""; ""; name; r; c; from; ""; ""; "" ] ->
        let r = Relative(name, { Row = int r; Column = int c }, from)
        [ name, r; from, r ]
    | [ ""; ""; ""; ""; ""; ""; ""; name; a; b ] ->
        let r = Between(name, a, b)
        [ name, r; a, r; b, r ]
    | _ -> failwith "Invalid instruction"


let solve relationMap query =
    let addColumn n columns =
        if Map.containsKey n columns then
            columns
        else
            Map.add n (Map.count columns) columns

    let addIfNew (columns, relations) name =
        if Map.containsKey name columns then
            columns, relations
        else
            addColumn name columns, Map.find name relationMap @ relations

    let rec findColumns (columns, frontier) =
        match frontier with
        | [] -> columns
        | Absolute _ :: rs -> findColumns (columns, rs)
        | Relative(a, _, b) :: rs -> [ a; b ] |> List.fold addIfNew (columns, rs) |> findColumns
        | Between(a, b, c) :: rs -> [ a; b; c ] |> List.fold addIfNew (columns, rs) |> findColumns

    let columns = findColumns (Map.ofList [ query, 0 ], Map.find query relationMap)

    let relations =
        relationMap
        |> Map.toSeq
        |> Seq.filter (fun (n, _) -> Map.containsKey n columns)
        |> Seq.collect snd
        |> Set.ofSeq
        |> Set.toList

    let system = Matrix.zeros (List.length relations) (Map.count columns + 2)
    let xc = Matrix.columns system - 2
    let yc = xc + 1

    relations
    |> List.iteri (fun row rel ->
        match rel with
        | Absolute(name, { Row = x; Column = y }) ->
            let c0 = Map.find name columns
            Matrix.set system row c0 Rational.One
            Matrix.set system row xc (rational x)
            Matrix.set system row yc (rational y)
        | Relative(name, { Row = x; Column = y }, from) ->
            let c0 = Map.find name columns
            let c1 = Map.find from columns
            Matrix.set system row c0 Rational.One
            Matrix.set system row c1 (rational -1)
            Matrix.set system row xc (rational x)
            Matrix.set system row yc (rational y)
        | Between(name, a, b) ->
            let c0 = Map.find name columns
            let c1 = Map.find a columns
            let c2 = Map.find b columns
            Matrix.set system row c0 Rational.One
            Matrix.set system row c1 (fraction -1 2)
            Matrix.set system row c2 (fraction -1 2))

    let solved = Matrix.gaussElimination 2 system
    let toInt = Rational.toInt >> Option.get >> int

    {
        Row = Matrix.get solved 0 xc |> toInt
        Column = Matrix.get solved 0 yc |> toInt
    }

let toString p = sprintf "%d,%d" p.Row p.Column

let part1 relationMap = solve relationMap "SHOVEL" |> toString

let part2 relationMap = solve relationMap "X" |> toString

let run =
    printfn "== Day 07 =="

    let relationMap =
        File.ReadAllLines "inputs/day07.txt"
        |> Seq.collect parseInstruction
        |> Seq.groupBy fst
        |> Seq.map (fun (k, v) -> k, v |> Seq.map snd |> Seq.toList)
        |> Map.ofSeq

    printfn "Part 1: %s" (part1 relationMap)
    printfn "Part 2: %s" (part2 relationMap)
    printfn ""
