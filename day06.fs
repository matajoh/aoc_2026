module Day06

open System.IO
open Extensions

let append ys existing =
    match existing with
    | Some xs -> Some(Set.union xs (Set.ofList ys))
    | None -> Some(Set.ofList ys)

let addForwardEdges x ys = Map.change x (append ys)

let addBackwardEdges x ys edges =
    ys |> List.fold (fun state y -> Map.change y (append [ x ]) state) edges

let addEdges edges x ys =
    edges |> addForwardEdges x ys |> addBackwardEdges x ys

let loadGraph path =
    let rec f edges (lines: string list) =
        match lines with
        | [] -> edges
        | head :: tail ->
            let parts = head.Split '-'
            let x = int parts.[0]
            let ys = parts.[1].Split ',' |> Seq.map int |> Seq.toList
            f (addEdges edges x ys) tail

    File.ReadAllLines path |> Array.toList |> f Map.empty

let findRoot count =
    let rec f i count =
        let sq = i * i

        if sq = count then i
        elif sq > count then failwith "Not a perfect square"
        else f (i + 1) count

    f 1 count

let distancesFrom edges corner =
    let rec f distance seen distances xs =
        if Set.count xs = 0 then
            Map.ofList distances
        else
            let ys = xs |> Seq.map (fun x -> Map.find x edges) |> Set.unionMany
            let ds = xs |> Seq.map (fun x -> x, distance) |> Seq.toList
            f (distance + 1) (Set.union seen xs) (distances @ ds) (ys - seen)

    f 1 (Set.singleton corner) [ (corner, 0) ] (Map.find corner edges)


let assemble (edges: Map<int, Set<int>>) =
    let size = findRoot (Map.count edges)

    let corner0 =
        edges
        |> Map.toSeq
        |> Seq.filter (fun (_, ys) -> Set.count ys = 2)
        |> Seq.map fst
        |> Seq.head

    let distances0 = distancesFrom edges corner0

    let corner1 =
        distances0
        |> Map.toSeq
        |> Seq.filter (fun (i, d) -> Set.count (Map.find i edges) = 2 && d = size - 1)
        |> Seq.head
        |> fst

    let distances1 = distancesFrom edges corner1

    edges
    |> Map.map (fun i _ ->
        let d0 = Map.find i distances0
        let d1 = Map.find i distances1
        let r = (d0 + d1 - size + 1) / 2
        { Row = r; Column = d0 - r })


let part1 positions =
    let size = findRoot (Map.count positions)
    let center = { Row = size / 2; Column = size / 2 }

    positions
    |> Map.toSeq
    |> Seq.filter (fun (_, p) -> p = center)
    |> Seq.exactlyOne
    |> fst

let AlignIndex = [ 1; 2; 3 ]

let AlignTarget =
    [
        { Row = 47; Column = 30 }
        { Row = 29; Column = 59 }
        { Row = 56; Column = 35 }
    ]

let isAligned ps =
    ps
    |> List.mapi (fun i p -> AlignTarget[i] - p)
    |> Set.ofList
    |> Set.count
    |> (=) 1


let findTransform xs =
    List.allPairs [ Position.swap; id ] [ Position.rot90; Position.rot180; Position.rot270; id ]
    |> List.map (fun (s, r) -> s >> r)
    |> List.tryPick (fun f ->
        if isAligned (xs |> List.map f) then
            let x = f xs[0]
            let dx = AlignTarget[0] - x
            let t = fun p -> p + dx
            Some(f >> t)
        else
            None)
    |> Option.get

let part2 pos =
    let ps = AlignIndex |> List.map (fun i -> Map.find i pos)
    let t = findTransform ps
    let p = t (Map.find 2026 pos)
    sprintf "%d,%d" p.Row p.Column

let run =
    printfn "== Day 06 =="

    let positions = loadGraph "inputs/day06.txt" |> assemble

    printfn "Part 1: %d" (part1 positions)
    printfn "Part 2: %s" (part2 positions)
    printfn ""
