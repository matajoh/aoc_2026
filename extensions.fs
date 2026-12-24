module Extensions

open System

module Position =
    type t =
        {
            Row: int
            Column: int
        }

        static member (+)(a, b) =
            {
                Row = a.Row + b.Row
                Column = a.Column + b.Column
            }

        static member (-)(a, b) =
            {
                Row = a.Row - b.Row
                Column = a.Column - b.Column
            }

        static member (~-) a = { Row = -a.Row; Column = -a.Column }

        static member (/)(a, b) =
            {
                Row = a.Row / b
                Column = a.Column / b
            }

    let create r c = { Row = r; Column = c }

    let neighbors8 p =
        let r = p.Row
        let c = p.Column

        seq {
            for rr in r - 1 .. r + 1 do
                for cc in c - 1 .. c + 1 do
                    if rr <> r || cc <> c then
                        yield { Row = rr; Column = cc }
        }

    let above p = { p with Row = p.Row - 1 }
    let right p = { p with Column = p.Column + 1 }
    let below p = { p with Row = p.Row + 1 }
    let left p = { p with Column = p.Column - 1 }

    let neighbors4 p =
        seq {
            above p
            right p
            below p
            left p
        }

    let squaredDistance a b =
        let dr = a.Row - b.Row
        let dc = a.Column - b.Column
        dr * dr + dc * dc

    let distance a b =
        abs (a.Row - b.Row) + abs (a.Column - b.Column)

    let row p = p.Row

    let column p = p.Column

    let add a b =
        {
            Row = a.Row + b.Row
            Column = a.Column + b.Column
        }

    let sub a b =
        {
            Row = a.Row - b.Row
            Column = a.Column - b.Column
        }

    let div a b =
        {
            Row = a.Row / b
            Column = a.Column / b
        }

    let negate a = { Row = -a.Row; Column = -a.Column }

    let rot90 a = { Row = a.Column; Column = -a.Row }

    let rot180 a = { Row = -a.Row; Column = -a.Column }

    let rot270 a = { Row = -a.Column; Column = a.Row }

    let swap a = { Row = a.Column; Column = a.Row }

    let toString a = sprintf "%d,%d" a.Row a.Column


module Array2D =
    let contains a r c =
        let rows = Array2D.length1 a
        let cols = Array2D.length2 a
        r >= 0 && r < rows && c >= 0 && c < cols

    let tryGet a (r, c) =
        if contains a r c then Some(Array2D.get a r c) else None

    let containsPos a p =
        contains a (Position.row p) (Position.column p)

    let getPos a p =
        Array2D.get a (Position.row p) (Position.column p)

    let tryGetPos a p =
        if containsPos a p then Some(getPos a p) else None

    let setPos a p v =
        Array2D.set a (Position.row p) (Position.column p) v

    let rowColumnIndices a =
        seq {
            for r in 0 .. Array2D.length1 a - 1 do
                for c in 0 .. Array2D.length2 a - 1 do
                    yield r, c
        }

    let toStrings a =
        seq {
            for r in 0 .. Array2D.length1 a - 1 do
                yield String a.[r, 0..]
        }

    let transpose a =
        let rows = Array2D.length1 a
        let cols = Array2D.length2 a
        let aT = Array2D.create cols rows (Array2D.get a 0 0)

        for r in 0 .. rows - 1 do
            for c in 0 .. cols - 1 do
                Array2D.set aT c r (Array2D.get a r c)

        aT

    let count a predicate =
        rowColumnIndices a
        |> Seq.fold (fun acc (r, c) -> if predicate (Array2D.get a r c) then acc + 1 else acc) 0


type Direction =
    | North
    | East
    | South
    | West

    static member turnRight d =
        match d with
        | North -> East
        | East -> South
        | South -> West
        | West -> North

    static member turnLeft d =
        match d with
        | North -> West
        | West -> South
        | South -> East
        | East -> North

    static member move n (p: Position.t) d =
        match d with
        | North -> { p with Row = p.Row - n }
        | East -> { p with Column = p.Column + n }
        | South -> { p with Row = p.Row + n }
        | West -> { p with Column = p.Column - n }

    static member opposite d =
        match d with
        | North -> South
        | East -> West
        | South -> North
        | West -> East

    static member next = Direction.move 1

    static member index =
        function
        | North -> 0
        | East -> 1
        | South -> 2
        | West -> 3

    static member numTurns a b =
        let diff = abs (Direction.index a - Direction.index b)
        if diff = 3 then 1 else diff

    static member Values = [ North; East; South; West ]


module Grid =
    type t<'a> when 'a: comparison =
        {
            Table: Map<Position.t, 'a>
            Rows: int
            Columns: int
        }

    let find key grid = Map.find key grid.Table

    let tryFind key grid = Map.tryFind key grid.Table

    let count grid = Map.count grid.Table

    let rows grid = grid.Rows

    let columns grid = grid.Columns

    let contains key grid = Map.containsKey key grid.Table

    let map mapping grid =
        {
            Rows = grid.Rows
            Columns = grid.Columns
            Table = Map.map mapping grid.Table
        }

    let choose mapping grid =
        let choose (k, v) =
            match v with
            | Some x -> Some(k, x)
            | None -> None

        let table =
            grid.Table
            |> Map.toList
            |> List.map (fun (k, v) -> k, mapping v)
            |> List.choose choose
            |> Map.ofList

        {
            Rows = grid.Rows
            Columns = grid.Columns
            Table = table
        }

    let chooseKeys mapping grid =
        let choose (k, v) =
            match k with
            | Some x -> Some(x, v)
            | None -> None

        let table =
            grid.Table
            |> Map.toList
            |> List.map (fun (k, v) -> mapping k, v)
            |> List.choose choose
            |> Map.ofList

        {
            Rows = grid.Rows
            Columns = grid.Columns
            Table = table
        }

    let add k v g = { g with Table = Map.add k v g.Table }

    let filter (vals: Set<'a>) grid =
        let f _ x = Set.contains x vals

        { grid with
            Table = Map.filter f grid.Table
        }

    let filterOut (vals: Set<'a>) grid =
        let f _ x = not (Set.contains x vals)

        { grid with
            Table = Map.filter f grid.Table
        }

    let findValue x grid =
        grid.Table |> Map.toList |> List.filter (fun (_, y) -> y = x) |> List.map fst

    let byRow grid =
        grid.Table
        |> Map.toList
        |> List.groupBy (fst >> Position.row)
        |> List.map (fun (r, xs) -> r, (xs |> List.map (fun (p, x) -> Position.column p, x)))

    let byColumn grid =
        grid.Table
        |> Map.toList
        |> List.groupBy (fst >> Position.column)
        |> List.map (fun (c, xs) -> c, (xs |> List.map (fun (p, x) -> Position.row p, x)))

    let isInside grid (p: Position.t) =
        not (p.Row < 0 || p.Row >= grid.Rows || p.Column < 0 || p.Column >= grid.Columns)

    let keys grid = Map.keys grid.Table |> Seq.toList

    let create rows columns table =
        {
            Rows = rows
            Columns = columns
            Table = table
        }

    let table grid = grid.Table

    let indexOf grid (pos: Position.t) = pos.Row * grid.Columns + pos.Column

    let toArray empty grid =
        let a = Array2D.create grid.Rows grid.Columns empty
        grid.Table |> Map.iter (fun p v -> Array2D.setPos a p v)
        a


module List =
    let print list =
        List.map
            (fun x ->
                printfn "%A" x
                x)
            list

    let binarySearch compare value list =
        let rec search left right =
            if left = right then
                ~~~left
            else
                let mid = (left + right) / 2
                let test = List.item mid list
                let cmp = compare value test

                if cmp < 0 then
                    search left mid
                elif cmp > 0 then
                    if right = mid + 1 then ~~~right else search mid right
                else
                    mid

        search 0 (List.length list - 1)

    let arange min max =
        seq {
            for i in min..max do
                yield i
        }
        |> Seq.toList

    let powrange x count =
        seq {
            let mutable x' = 1UL

            for _ in 1..count do
                yield x'
                x' <- x' * x
        }
        |> Seq.toList

    let toGrid list =
        let rows = List.length list
        let columns = list |> List.map Seq.length |> List.max

        let table =
            list
            |> List.map (Seq.indexed >> Seq.toList)
            |> List.indexed
            |> List.collect (fun (r, xs) -> xs |> List.map (fun (c, x) -> Position.create r c, x))
            |> Map.ofList

        Grid.create rows columns table

    let toArray empty mapper list =
        let rows = List.length list
        let columns = list |> List.map Seq.length |> List.max
        let a = Array2D.create rows columns empty

        list
        |> List.map (Seq.map mapper >> Seq.toList)
        |> List.iteri (fun r xs -> xs |> List.iteri (fun c x -> Array2D.set a r c x))

        a

    let permutations list =
        let rec inserts e =
            function
            | [] -> [ [ e ] ]
            | x :: xs as list -> (e :: list) :: (inserts e xs |> List.map (fun xs' -> x :: xs'))

        List.fold (fun accum x -> List.collect (inserts x) accum) [ [] ] list

    let selfPairs list =
        let rec f remaining =
            match remaining with
            | [] -> Seq.empty
            | x :: xs ->
                seq {
                    yield! xs |> Seq.map (fun y -> x, y)
                    yield! f xs
                }

        f list

module String =
    let split (separator: String) (string: String) = string.Split separator |> Array.toList

    let splitRemoveEmpty (separator: String) (string: String) =
        string.Split(separator, StringSplitOptions.RemoveEmptyEntries) |> Array.toList

    let trim (string: String) = string.Trim()

    let substring (string: String) startIndex length = string.Substring(startIndex, length)

    let contains (string: String) (c: char) = string.Contains c

module UnionFind =
    type t<'a> when 'a: comparison =
        {
            Parents: Map<'a, 'a>
            Sizes: Map<'a, int>
        }

    let create values =
        {
            Parents = values |> List.map (fun x -> x, x) |> Map.ofList
            Sizes = values |> List.map (fun x -> x, 1) |> Map.ofList
        }

    let find a t =
        let rec f x =
            let p = t.Parents[x]
            if p = x then x else f p

        f a

    let unify a b t =
        let ra = find a t
        let rb = find b t

        if ra <> rb then
            let sa, sb = t.Sizes[ra], t.Sizes[rb]
            let root, child = if sa >= sb then ra, rb else rb, ra

            {
                Parents = Map.add child root t.Parents
                Sizes = Map.add root (sa + sb) t.Sizes
            }
        else
            t
