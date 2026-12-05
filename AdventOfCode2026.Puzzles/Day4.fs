namespace AdventOfCode2026

open System

[<Puzzle>]
module Day4 =
    type private Colour =
        | Red
        | Orange
        | Yellow
        | Green
        | Blue
        | Violet

    let private charToColour x =
        match x with
        | 'r' -> Red
        | 'o' -> Orange
        | 'y' -> Yellow
        | 'g' -> Green
        | 'b' -> Blue
        | 'v' -> Violet
        | _ -> raise (Exception())

    let private colourToChar x =
        match x with
        | Red -> 'r'
        | Orange -> 'o'
        | Yellow -> 'y'
        | Green -> 'g'
        | Blue -> 'b'
        | Violet -> 'v'

    let solve _ _ =

        ()
