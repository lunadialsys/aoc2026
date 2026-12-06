[<AdventOfCode2026.Puzzle>]
module AdventOfCode2026.Puzzles.Day4

open System

type private Colour =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet
    | Wildcard

let private charToColour x =
    match x with
    | 'r' -> Red
    | 'o' -> Orange
    | 'y' -> Yellow
    | 'g' -> Green
    | 'b' -> Blue
    | 'v' -> Violet
    | '?' -> Wildcard
    | _ -> raise (Exception())

let private colourToChar x =
    match x with
    | Red -> 'r'
    | Orange -> 'o'
    | Yellow -> 'y'
    | Green -> 'g'
    | Blue -> 'b'
    | Violet -> 'v'
    | Wildcard -> '?'

let private processLine (line: string) =
    let colours = seq { for i in line.ToCharArray() -> charToColour i }

    let minimumColourSet =
        colours
        |> Seq.mapi (fun x y -> (y, x))
        |> Seq.filter (fun x -> fst x <> Wildcard)
        |> Seq.toList

    let minimumColourCount = max (List.length minimumColourSet) 1
    
    for x in minimumColourSet do
        printf $"({fst x}, {snd x}) "

    printf $"[{minimumColourCount}]"
    printfn ""

let private partOne input =
    for x in input do
        printf $"{x}: "
        processLine x

let solve (inp: string) part =
    let split =
        inp.Split("\n")
        |> Array.map _.Trim()
        |> Array.filter (fun x -> not (String.IsNullOrWhiteSpace(x)))

    match part with
    | 1 -> partOne split
    | _ -> raise (Exception())
