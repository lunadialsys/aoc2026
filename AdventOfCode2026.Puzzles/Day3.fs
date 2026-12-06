[<AdventOfCode2026.Puzzle>]
module AdventOfCode2026.Puzzles.Day3

open System

// overengineered solution? nah, this one calls it the right amount of engineered :>
type private Map<'a> =
    struct
        new(cells': 'a list list) = { cells = cells' }

        val cells: 'a list list

        member this.width = (List.length this.cells[0]) - 1
        member this.height = (List.length this.cells) - 1

        member this.lookup x y : 'a option =
            if x >= 0 && x <= this.width && y >= 0 && y <= this.height then
                Some(this.cells[y][x])
            else
                None

        member this.asSeq =
            let width = this.width
            let height = this.height
            let lookup = this.lookup

            seq {
                for y in 0..width do
                    for x in 0..height do
                        yield (x, y, lookup x y)
            }
    end

type private Point = int * int

let private parseToMap (input: string) =
    input.Trim().Split("\n")
    |> Array.map (fun e -> e.Trim().ToCharArray() |> Array.map (fun f -> f = '#') |> Array.toList)
    |> Array.toList
    |> Map<_>

let private restOfTreesOnRow (m: Map<_>) x y =
    let rec inner state (ofs: int) =
        match m.lookup (x + ofs) y with
        | None -> state
        | Some(v) ->
            if v then
                inner (List.append state [(x+ofs), y]) (ofs + 1)
            else
                inner state (ofs + 1)
    inner [] 1

let private thd (_,_,el) = el

let private partOne input =
    let squaresFrom (map: Map<_>) fx fy =
        restOfTreesOnRow map fx fy
        // TODO debug why this counts more squares than it should
        |> Seq.map (fun second ->
            let sx, sy = second
            let distance = sx - fx
            let thdx, thdy = fx, (fy + distance)
            let fthx, fthy = (fx + distance), sy
            let third = map.lookup thdx thdy
            let fourth = map.lookup fthx fthy
            (third, fourth))
        |> Seq.map (function
            | Some(true),Some(true) -> (fx,fy,true)
            | _ -> (fx,fy,false))
        |> Seq.filter thd

    let oneSquare map tup =
        match tup with
        | _, _, None -> raise (Exception("What?"))
        | x, y, Some(true) -> (squaresFrom map x y) |> Seq.map (fun x -> printfn $"%A{x}"; x) |> Seq.length
        | _ -> 0

    let map = parseToMap input
    let step = oneSquare map
    let squares = map.asSeq |> Seq.map step |> Seq.fold (fun acc x -> acc + x) 0
    printfn $"{squares}"

let solve inp part =
    match part with
    | 1 -> partOne inp
    | _ -> raise (Exception())
