module Day09

open System.IO
open Extensions

type trace =
    | Obstruction
    | Damaged
    | Vertical
    | Horizontal
    | BelowRight
    | BelowLeft
    | AboveRight
    | AboveLeft

let ofChar =
    function
    | '#' -> Obstruction
    | '.' -> Damaged
    | '|' -> Vertical
    | '-' -> Horizontal
    | 'F' -> BelowRight
    | '7' -> BelowLeft
    | 'L' -> AboveRight
    | 'J' -> AboveLeft
    | _ -> failwith "Invalid trace"


let printTime board =
    let traceTime pos trace =
        let row = Position.row pos |> int64
        let col = Position.column pos |> int64
        let positionFactor = 1L + row + col * 1000L

        match trace with
        | Vertical -> positionFactor * 2L
        | Horizontal -> positionFactor * 3L
        | BelowRight -> positionFactor * 5L
        | BelowLeft -> positionFactor * 7L
        | AboveRight -> positionFactor * 11L
        | AboveLeft -> positionFactor * 13L
        | _ -> 0L

    board |> Grid.map traceTime |> Grid.table |> Map.values |> Seq.sum

type neighbor =
    | Above
    | Right
    | Below
    | Left

let connects strict needed =
    function
    | Some Damaged -> not strict
    | Some Vertical -> needed = Above || needed = Below
    | Some Horizontal -> needed = Left || needed = Right
    | Some BelowRight -> needed = Below || needed = Right
    | Some BelowLeft -> needed = Below || needed = Left
    | Some AboveRight -> needed = Above || needed = Right
    | Some AboveLeft -> needed = Above || needed = Left
    | _ -> false

let neighborOffsets =
    [
        Above, Below, Position.above
        Right, Left, Position.right
        Below, Above, Position.below
        Left, Right, Position.left
    ]

let neighborsOf strict pos traces =
    neighborOffsets
    |> List.choose (fun (dir, needed, step) ->
        if Grid.tryFind (step pos) traces |> connects strict needed then
            Some dir
        else
            None)

let traceFor (a, b) =
    let pair = if b < a then b, a else a, b

    match pair with
    | a, b when a = b -> None
    | Above, Right -> Some AboveRight
    | Above, Below -> Some Vertical
    | Above, Left -> Some AboveLeft
    | Right, Below -> Some BelowRight
    | Right, Left -> Some Horizontal
    | Below, Left -> Some BelowLeft
    | _ -> failwith "Invalid args"

let deduceTraceAtPosition traces pos =
    let trace = Grid.find pos traces

    if trace <> Damaged then
        pos, None
    else
        match neighborsOf true pos traces with
        | [ a; b ] -> pos, traceFor (a, b)
        | _ ->
            match neighborsOf false pos traces with
            | [ a; b ] -> pos, traceFor (a, b)
            | _ -> pos, None

let deduce positions traces =
    let rec f positions t =
        let deductable, remaining =
            positions
            |> List.map (deduceTraceAtPosition t)
            |> List.partition (fun (_, t) -> Option.isSome t)

        if List.isEmpty deductable then
            t, List.map fst remaining
        else
            deductable
            |> List.fold (fun acc (p, t) -> Grid.add p (Option.get t) acc) t
            |> f (List.map fst remaining)

    f positions traces

let setup traces =
    let damaged =
        Grid.table traces
        |> Map.filter (fun _ t -> t = Damaged)
        |> Map.keys
        |> Seq.toList

    traces |> deduce damaged


let part1 = printTime

module CircuitBoard =
    type t =
        {
            Traces: Grid.t<trace>
            Damaged: Position.t list
        }

    let tracesAt pos t =
        let strictNeighbors = neighborsOf true pos t.Traces

        if List.length strictNeighbors = 2 then
            [ traceFor (strictNeighbors[0], strictNeighbors[1]) |> Option.get ]
        elif List.length strictNeighbors = 1 then
            let looseNeighbors = neighborsOf false pos t.Traces

            List.allPairs strictNeighbors looseNeighbors |> List.choose traceFor
        elif List.length strictNeighbors = 0 then
            let looseNeighbors = neighborsOf false pos t.Traces
            List.selfPairs looseNeighbors |> Seq.choose traceFor |> Seq.toList
        else
            // no valid traces
            []

    let validateConnected connected traces =
        let rec f start remaining count prev p =
            let trace = Grid.find p traces

            if trace = Damaged then
                if Set.isEmpty remaining then
                    Some traces
                else
                    let restart = Seq.head remaining
                    f restart remaining 1 restart restart
            else
                let p1, p2 =
                    match trace with
                    | AboveRight -> Position.above p, Position.right p
                    | Vertical -> Position.above p, Position.below p
                    | AboveLeft -> Position.above p, Position.left p
                    | BelowRight -> Position.right p, Position.below p
                    | Horizontal -> Position.right p, Position.left p
                    | BelowLeft -> Position.below p, Position.left p
                    | _ -> failwith "Invalid tile"

                let next = if p1 = prev then p2 else p1

                if next = start then
                    if count < Grid.count traces then None else Some traces
                else
                    f start (Set.remove p remaining) (count + 1) p next

        let deduced = List.filter (fun p -> Grid.find p traces <> Damaged) connected
        let start = List.head deduced
        f start (Set.ofList deduced) 1 start start

    let place traces pos trace =
        let rec f connected frontier =
            match frontier with
            | [] -> connected
            | x :: xs when not (Grid.contains x traces) -> f connected xs
            | x :: xs when Grid.find x traces <> Damaged -> f connected xs
            | x :: xs when Set.contains x connected -> f connected xs
            | x :: xs -> f (Set.add x connected) (List.ofSeq (Position.neighbors4 x) @ xs)

        let connected = f Set.empty [ pos ] |> Set.toList

        traces
        |> Grid.add pos trace
        |> deduce connected
        |> fst
        |> validateConnected connected

    let isComplete t = List.length t.Damaged = 0

    let next t =
        match t.Damaged with
        | [] -> []
        | x :: xs when Grid.find x t.Traces <> Damaged -> [ { t with Damaged = xs } ]
        | x :: xs ->
            tracesAt x t
            |> List.choose (place t.Traces x)
            |> List.map (fun traces -> { Traces = traces; Damaged = xs })

    let complete t =
        let rec f frontier =
            match frontier with
            | [] -> failwith "logic error"
            | x :: _ when isComplete x -> x
            | x :: xs -> f (next x @ xs)

        f [ t ]

    let create traces damaged = { Traces = traces; Damaged = damaged }

    let traces t = t.Traces

let part2 traces damaged =
    CircuitBoard.create traces damaged
    |> CircuitBoard.complete
    |> CircuitBoard.traces
    |> printTime

let run =
    printfn "== Day 09 =="

    let traces, damaged =
        File.ReadAllLines "inputs/day09.txt"
        |> Seq.map (fun line -> line |> Seq.map ofChar |> Seq.toList)
        |> Seq.toList
        |> List.toGrid
        |> Grid.filterOut (Set.singleton Obstruction)
        |> setup

    printfn "Part 1: %d" (part1 traces)
    printfn "Part 2: %d" (part2 traces damaged)
    printfn ""
