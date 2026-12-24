module Algorithms

open System
open System.Collections.Generic


module private State =
    type t<'S, 'D> when 'S: comparison and 'D: comparison =
        {
            GScore: Map<'S, 'D>
            CameFrom: Map<'S, 'S list>
        }


    let create zero s =
        {
            GScore = Map.ofList [ (s, zero) ]
            CameFrom = Map.empty
        }

    let addNeighbor x y gs fs s =
        { s with
            GScore = Map.add y gs s.GScore
            CameFrom = Map.add y [ x ] s.CameFrom
        }

    let addAlternatePath x y s =
        let xs = Map.find y s.CameFrom

        { s with
            CameFrom = Map.add y (x :: xs) s.CameFrom
        }

    let gscore x state = Map.find x state.GScore

    let reconstructPaths x s =
        let rec f path y =
            match Map.tryFind y s.CameFrom with
            | Some parents -> parents |> Seq.collect (f (y :: path))
            | None -> seq { y :: path }

        f [] x


module AStar =
    type t<'S, 'D> =
        {
            Distance: 'S -> 'S -> 'D
            Heuristic: 'S -> 'D
            Neighbors: 'S -> 'S seq
            IsGoal: 'S -> bool
            Zero: 'D
            Add: 'D -> 'D -> 'D
        }

    let inline create distance heuristic neighbors goal =
        {
            Distance = distance
            Heuristic = heuristic
            Neighbors = neighbors
            IsGoal = goal
            Zero = LanguagePrimitives.GenericZero
            Add = (+)
        }

    let tryFindMinPath start astar =
        let queue = new PriorityQueue<'S, 'D>()
        let gScore = new Dictionary<'S, 'D>()
        let cameFrom = new Dictionary<'S, 'S>()
        let closed = new HashSet<'S>()

        let rec reconstructPath path current =
            match cameFrom.TryGetValue current with
            | false, _ -> current :: path
            | true, x -> reconstructPath (current :: path) x

        queue.Enqueue(start, astar.Heuristic start)
        gScore.Add(start, astar.Zero)

        let rec f () =
            match queue.TryDequeue() with
            | false, _, _ -> None
            | true, x, _ when closed.Contains x -> f ()
            | true, x, _ ->
                if astar.IsGoal x then
                    reconstructPath [] x |> Some
                else
                    let gs = gScore[x]

                    astar.Neighbors x
                    |> Seq.iter (fun n ->
                        let tentativeG = astar.Add gs (astar.Distance x n)

                        match gScore.TryGetValue n with
                        | true, g when g <= tentativeG -> ()
                        | _ ->
                            gScore[n] <- tentativeG
                            cameFrom[n] <- x
                            queue.Enqueue(n, astar.Add tentativeG (astar.Heuristic n)))

                    f ()

        f ()

    let tryFindMinCost start astar =
        let queue = new PriorityQueue<'S, 'D>()
        let gScore = new Dictionary<'S, 'D>()
        let closed = new HashSet<'S>()

        queue.Enqueue(start, astar.Heuristic start)
        gScore.Add(start, astar.Zero)

        let rec f () =
            match queue.TryDequeue() with
            | false, _, _ -> None
            | true, x, _ when closed.Contains x -> f ()
            | true, x, _ ->
                let gs = gScore[x]

                if astar.IsGoal x then
                    Some gs
                else
                    astar.Neighbors x
                    |> Seq.iter (fun n ->
                        let tentativeG = astar.Add gs (astar.Distance x n)

                        match gScore.TryGetValue n with
                        | true, g when g <= tentativeG -> ()
                        | _ ->
                            gScore[n] <- tentativeG
                            queue.Enqueue(n, astar.Add tentativeG (astar.Heuristic n)))

                    f ()

        f ()

    let findMinPath start astar =
        match tryFindMinPath start astar with
        | Some path -> path
        | None -> failwith "Unable to find path to goal"

    let findMinCost start astar =
        match tryFindMinCost start astar with
        | Some cost -> cost
        | None -> failwith "Unable to find path to goal"


type prefixTreeNode =
    {
        Children: Map<char, prefixTreeNode>
        Prefix: string
        IsLeaf: bool
    }


module PrefixTree =
    let findPrefixes str node =
        let rec f ps s n =
            match s with
            | [] -> ps
            | x :: xs ->
                match Map.tryFind x n.Children with
                | Some n' -> if n'.IsLeaf then f (n'.Prefix :: ps) xs n' else f ps xs n'
                | None -> ps

        f [] str node

    let build strings =
        let rec f p s =
            let children =
                s
                |> List.filter (List.isEmpty >> not)
                |> List.groupBy List.head
                |> List.map (fun (c, group) -> (c, f (c :: p) (group |> List.map List.tail)))
                |> Map.ofList

            {
                Children = children
                Prefix = p |> List.rev |> List.toArray |> String
                IsLeaf = List.exists List.isEmpty s
            }

        f [] strings


type kdTree<'p> =
    {
        Distance: 'p -> 'p -> int
        Select: int -> 'p -> int
        MaxDimension: int
        MaxPerNode: int
    }


type kdTreeNode<'p> =
    {
        Left: Option<kdTreeNode<'p>>
        Right: Option<kdTreeNode<'p>>
        Dimension: int
        Split: int
        Points: 'p list
    }


module KDTree =
    let isLeaf n = n.Dimension = -1

    let build points kdtree =
        let rec f points =
            match points with
            | [] -> None
            | _ when List.length points < kdtree.MaxPerNode ->
                Some
                    {
                        Left = None
                        Right = None
                        Dimension = (-1)
                        Split = 0
                        Points = points
                    }
            | _ ->
                let d, _, s =
                    seq {
                        for i in 0 .. kdtree.MaxDimension do
                            let dim = points |> List.map (kdtree.Select i) |> List.sort
                            yield i, List.last dim - List.head dim, dim.[List.length dim / 2]
                    }
                    |> Seq.maxBy (fun (_, b, _) -> b)

                let left = points |> List.filter (fun p -> kdtree.Select d p < s) |> f
                let right = points |> List.filter (fun p -> kdtree.Select d p >= s) |> f

                Some
                    {
                        Left = left
                        Right = right
                        Dimension = d
                        Split = s
                        Points = []
                    }

        f points |> Option.get

    let search kdtree r d p =
        let rec f ns frontier =
            match frontier with
            | [] -> List.concat ns
            | None :: xs -> f ns xs
            | (Some x) :: xs ->
                if isLeaf x then
                    let n = x.Points |> List.filter (fun p' -> kdtree.Distance p p' <= d)
                    f (n :: ns) xs
                else
                    let pi = kdtree.Select x.Dimension p

                    if pi < x.Split then
                        if x.Split - pi <= d then
                            f ns (x.Left :: x.Right :: xs)
                        else
                            f ns (x.Left :: xs)
                    else if pi - x.Split <= d then
                        f ns (x.Right :: x.Left :: xs)
                    else
                        f ns (x.Right :: xs)

        f [] [ Some r ]


type graphNode =
    {
        Index: int
        Name: string
        Degree: int
    }


type graph =
    {
        Nodes: graphNode array
        Edges: Set<int> array
    }


module Graph =
    open System.Collections.Generic
    let size g = Array.length g.Nodes


    let edges g i = g.Edges.[i]


    let name g i = g.Nodes.[i].Name

    let degree g i = g.Nodes.[i].Degree


    let hasEdge g (i, j) = g.Edges.[i].Contains(j)


    let degeneracyOrdering g =
        g.Nodes |> Seq.sortBy (fun n -> n.Degree) |> Seq.map (fun n -> n.Index)


    let fromList list =
        let lookup = new Dictionary<string, int>()
        let degree = new Dictionary<int, int>()
        let edges = new List<int * int>()

        let addNode s =
            if lookup.ContainsKey(s) then
                let i = lookup.[s]
                degree.[i] <- 1 + degree.[i]
                i
            else
                let i = lookup.Count
                lookup.[s] <- i
                degree.[i] <- 1
                i

        for a, b in list do
            let i = addNode a
            let j = addNode b
            edges.Add((i, j))
            edges.Add((j, i))

        let nodes =
            lookup
            |> Seq.map (fun kv -> kv.Key, kv.Value)
            |> Seq.toList
            |> Seq.sortBy snd
            |> Seq.map (fun (n, i) ->
                {
                    Name = n
                    Index = i
                    Degree = degree.[i]
                })
            |> Seq.toArray

        let edgeLookup =
            edges
            |> Seq.groupBy fst
            |> Seq.sortBy fst
            |> Seq.map (fun (_, js) -> (js |> Seq.map snd |> set))
            |> Seq.toArray

        { Nodes = nodes; Edges = edgeLookup }


    let clique3 g i =
        let ie = (edges g i)

        seq {
            for j in ie do
                for k in Set.intersect ie (edges g j) do
                    yield [ i; j; k ]
        }
        |> Seq.map (List.sort)
        |> Seq.map (fun x -> x.[0], x.[1], x.[2])


    let maximalCliques g =

        let rec bronKerbosch2 R P X =
            seq {
                if Set.isEmpty P && Set.isEmpty X then
                    yield R
                else
                    let mutable P' = P
                    let mutable X' = X
                    let u = (Set.union P X) |> Seq.maxBy (degree g)

                    for v in Set.difference P (edges g u) do
                        let vn = edges g v
                        yield! bronKerbosch2 (Set.add v R) (Set.intersect P' vn) (Set.intersect X' vn)
                        P' <- Set.remove v P'
                        X' <- Set.add v X'
            }

        let rec bronKerbosch3 g =
            let mutable P = [ 0 .. size g - 1 ] |> set
            let mutable X = Set.empty

            seq {
                for v in degeneracyOrdering g do
                    let vn = edges g v
                    yield! bronKerbosch2 (Set.singleton v) (Set.intersect P vn) (Set.intersect X vn)
                    P <- Set.remove v P
                    X <- Set.add v X
            }

        bronKerbosch3 g


module Dijkstra =
    type t<'S, 'D> when 'S: comparison and 'D: comparison =
        {
            Neighbors: 'S -> 'S seq
            Weight: 'S -> 'S -> 'D
            IsGoal: 'S -> bool
            Zero: 'D
            Add: 'D -> 'D -> 'D
        }

    let inline create neighbors weight isGoal =
        {
            Neighbors = neighbors
            Weight = weight
            IsGoal = isGoal
            Zero = LanguagePrimitives.GenericZero
            Add = (+)
        }

    let computePaths start t =
        let priorityQueue = new PriorityQueue<'S, 'D>()
        priorityQueue.Enqueue(start, t.Zero)

        let rec f (distances: Map<'S, 'D>, previous: Map<'S, 'S>) =
            match priorityQueue.TryDequeue() with
            | false, _, _ -> distances, previous
            | true, u, d ->
                match Map.tryFind u distances with
                | Some d' when d' < d -> f (distances, previous)
                | _ ->
                    if t.IsGoal u then
                        distances, previous
                    else
                        t.Neighbors u
                        |> Seq.fold
                            (fun (dist, prev) n ->
                                let alt = t.Add d (t.Weight u n)

                                match Map.tryFind n dist with
                                | Some a when a < alt -> dist, prev
                                | _ ->
                                    priorityQueue.Enqueue(n, alt)
                                    Map.add n alt dist, Map.add n u previous)
                            (distances, previous)
                        |> f

        f (Map.ofList [ (start, t.Zero) ], Map.empty)

    let computeDistances start t =
        let priorityQueue = new PriorityQueue<'S, 'D>()
        priorityQueue.Enqueue(start, t.Zero)

        let rec f distances : Map<'S, 'D> =
            match priorityQueue.TryDequeue() with
            | false, _, _ -> distances
            | true, u, d ->
                match Map.tryFind u distances with
                | Some d' when d' < d -> f distances
                | _ ->
                    if t.IsGoal u then
                        distances
                    else
                        t.Neighbors u
                        |> Seq.fold
                            (fun dist n ->
                                let alt = t.Add d (t.Weight u n)

                                match Map.tryFind n dist with
                                | Some a when a <= alt -> dist
                                | _ ->
                                    priorityQueue.Enqueue(n, alt)
                                    Map.add n alt dist)
                            distances
                        |> f

        f (Map.ofList [ (start, t.Zero) ])
