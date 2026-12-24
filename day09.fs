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
    let traceTime r c trace =
        let row = int64 r
        let col = int64 c
        let positionFactor = 1L + row + col * 1000L

        match trace with
        | Vertical -> positionFactor * 2L
        | Horizontal -> positionFactor * 3L
        | BelowRight -> positionFactor * 5L
        | BelowLeft -> positionFactor * 7L
        | AboveRight -> positionFactor * 11L
        | AboveLeft -> positionFactor * 13L
        | _ -> 0L

    Array2D.rowColumnIndices board
    |> Seq.map (fun (r, c) -> traceTime r c (Array2D.get board r c))
    |> Seq.sum

type neighbor =
    | Above
    | Right
    | Below
    | Left

let connects strict needed =
    function
    | Damaged -> not strict
    | Vertical -> needed = Above || needed = Below
    | Horizontal -> needed = Left || needed = Right
    | BelowRight -> needed = Below || needed = Right
    | BelowLeft -> needed = Below || needed = Left
    | AboveRight -> needed = Above || needed = Right
    | AboveLeft -> needed = Above || needed = Left
    | Obstruction -> false

let neighborOffsets =
    [
        Above, Below, Position.above
        Right, Left, Position.right
        Below, Above, Position.below
        Left, Right, Position.left
    ]

let traceOrObstruction traces p =
    if Array2D.containsPos traces p then
        Array2D.getPos traces p
    else
        Obstruction

let neighborsOf strict pos traces =
    neighborOffsets
    |> List.choose (fun (dir, needed, step) ->
        if traceOrObstruction traces (step pos) |> connects strict needed then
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
    let trace = Array2D.getPos traces pos

    if trace <> Damaged then
        pos, None
    else
        match neighborsOf true pos traces with
        | [ a; b ] -> pos, traceFor (a, b)
        | _ ->
            match neighborsOf false pos traces with
            | [ a; b ] -> pos, traceFor (a, b)
            | _ -> pos, None

let deduce traces positions =
    let rec f positions =
        let deductable, remaining =
            positions
            |> List.map (deduceTraceAtPosition traces)
            |> List.partition (fun (_, t) -> Option.isSome t)

        if List.isEmpty deductable then
            List.map fst remaining
        else
            deductable |> List.iter (fun (p, t) -> Array2D.setPos traces p (Option.get t))
            f (List.map fst remaining)

    f positions

let setup traces =
    let damaged =
        Array2D.rowColumnIndices traces
        |> Seq.choose (fun (r, c) ->
            if Array2D.get traces r c = Damaged then
                Some(Position.create r c)
            else
                None)
        |> Seq.toList

    deduce traces damaged


let part1 = printTime

module CircuitBoard =
    open System.Collections.Generic

    type t =
        {
            Traces: trace array2d
            Damaged: Position.t list
            Count: int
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

    let validateConnected circuit traces connected =
        let rec f start remaining count prev p =
            let trace = traceOrObstruction traces p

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
                    if count < circuit then None else Some traces
                else
                    f start (Set.remove p remaining) (count + 1) p next

        let deduced =
            List.filter (fun p -> traceOrObstruction traces p <> Damaged) connected

        let start = List.head deduced
        f start (Set.ofList deduced) 1 start start

    let place t connected pos trace =
        let traces = Array2D.copy t.Traces
        Array2D.setPos traces pos trace
        deduce traces connected |> ignore
        validateConnected t.Count traces connected

    let isComplete t = List.length t.Damaged = 0

    let next t =
        let rec f (connected: HashSet<Position.t>) frontier =
            match frontier with
            | [] -> connected
            | x :: xs ->
                match traceOrObstruction t.Traces x with
                | Obstruction -> f connected xs
                | Damaged ->
                    if connected.Add x then
                        f connected (List.ofSeq (Position.neighbors4 x) @ xs)
                    else
                        f connected xs
                | _ -> f connected xs

        match t.Damaged with
        | [] -> []
        | x :: xs when traceOrObstruction t.Traces x <> Damaged -> [ { t with Damaged = xs } ]
        | x :: xs ->

            let connected = f (new HashSet<Position.t>()) [ x ] |> Seq.toList

            tracesAt x t
            |> List.choose (place t connected x)
            |> List.map (fun traces -> { t with Traces = traces; Damaged = xs })

    let complete t =
        let rec f frontier =
            match frontier with
            | [] -> failwith "logic error"
            | x :: _ when isComplete x -> x
            | x :: xs -> f (next x @ xs)

        f [ t ]

    let create traces damaged =
        {
            Traces = traces
            Damaged = damaged
            Count = Array2D.count traces (fun t -> t <> Obstruction)
        }

    let traces t = t.Traces

let part2 traces damaged =
    CircuitBoard.create traces damaged
    |> CircuitBoard.complete
    |> CircuitBoard.traces
    |> printTime

let run =
    printfn "== Day 09 =="

    let traces =
        File.ReadAllLines "inputs/day09.txt"
        |> Seq.toList
        |> List.toArray Obstruction ofChar

    let damaged = setup traces

    printfn "Part 1: %d" (part1 traces)
    printfn "Part 2: %d" (part2 traces damaged)
    printfn ""
