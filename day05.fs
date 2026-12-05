module Day05

open System.IO

module FancyMicrowave =
    type Button =
        | Append of char
        | Multiply of int
        | Divide of int
        | Replace of char * char
        | Oct
        | Bksp

    type t =
        {
            Display: string
            Buttons: Button list
            NumPresses: int
            MaxLength: int
        }

    let parse text =
        let rec f buttons s =
            let length = String.length s

            if length = 0 then
                buttons
            else
                let endIndex = s.IndexOf ']'

                let rem =
                    if endIndex = length - 1 then
                        ""
                    else
                        s.Substring(endIndex + 2)

                let desc = s.Substring(1, endIndex - 1) |> Seq.toList

                match desc with
                | [ 'o'; 'c'; 't' ] -> f (Oct :: buttons) rem
                | [ 'b'; 'k'; 's'; 'p' ] -> f (Bksp :: buttons) rem
                | [ a ] -> f (Append a :: buttons) rem
                | [ '*'; a ] -> f (Multiply(int a - int '0') :: buttons) rem
                | [ '/'; a ] -> f (Divide(int a - int '0') :: buttons) rem
                | [ a; '-'; '>'; b ] -> f (Replace(a, b) :: buttons) rem
                | _ -> failwith "Invalid input"

        {
            Display = "0"
            Buttons = f [] text
            NumPresses = 0
            MaxLength = 4
        }

    let press t button =
        let length = String.length t.Display

        let display =
            match button with
            | Append a when t.Display = "0" -> a.ToString()
            | Append a -> sprintf "%s%c" t.Display a
            | Multiply a -> sprintf "%i" ((t.Display |> int) * a)
            | Divide a -> sprintf "%i" ((t.Display |> int) / a)
            | Replace(a, b) -> t.Display.Replace(a, b)
            | Oct -> sprintf "%o" (t.Display |> int)
            | Bksp when length = 1 -> "0"
            | Bksp -> t.Display.Substring(0, length - 1)

        if String.length display > t.MaxLength then
            None
        else
            Some
                { t with
                    Display = display
                    NumPresses = t.NumPresses + 1
                }

    let explore maxPresses t =
        let rec f explored frontier =
            match frontier with
            | [] -> explored |> Seq.map int
            | m :: ms when Set.contains m.Display explored -> f explored ms
            | m :: ms ->
                let e' = Set.add m.Display explored

                if m.NumPresses = maxPresses then
                    f e' ms
                else
                    t.Buttons |> List.choose (press m) |> List.append ms |> f e'

        f Set.empty [ t ]


let part1 t = FancyMicrowave.explore 3 t |> Seq.sum


let part2 t =
    FancyMicrowave.explore System.Int32.MaxValue t |> Seq.sum


let run =
    printfn "== Day 05 =="

    let microwave = File.ReadAllText "inputs/day05.txt" |> FancyMicrowave.parse

    printfn "Part 1: %d" (part1 microwave)
    printfn "Part 2: %d" (part2 microwave)
    printfn ""
