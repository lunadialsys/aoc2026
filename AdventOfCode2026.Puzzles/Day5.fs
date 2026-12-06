[<AdventOfCode2026.Puzzle>]
module AdventOfCode2026.Puzzles.Day5

open System
open System.Collections.Generic
open System.Text.RegularExpressions

type private Button =
    | Number of int
    | Mul of int
    | Div of int
    | Permute of int * int
    | Octal
    | Backspace

let private mkPattern ptn str =
    let re = Regex.Match(str, ptn)

    if re.Success then
        Some(re.Groups |> Seq.skip 1 |> Seq.map (fun x -> Int32.Parse x.Value) |> Seq.toList)
    else
        None

let private (|NumberPattern|_|) = mkPattern @"(\d+)"
let private (|MulPattern|_|) = mkPattern @"\*(\d+)"
let private (|DivPattern|_|) = mkPattern @"\/(\d+)"
let private (|PermutePattern|_|) = mkPattern @"(\d)->(\d)"

let private parseButton str =
    match str with
    | "oct" -> Octal
    | "bksp" -> Backspace
    | MulPattern [ e ] -> Mul(e)
    | DivPattern [ e ] -> Div(e)
    | PermutePattern [ away; toward ] -> Permute(away, toward)
    | NumberPattern [ e ] -> Number(e)
    | _ -> raise (Exception("Huh?"))

let private applyButton display button =
    let evalNewText d =
        let v =
            match button with
            | Octal -> Convert.ToString(Int32.Parse d, 8)
            | Backspace -> d.Substring(0, d.Length - 1)
            | Number n -> d + $"{n}"
            | Mul n -> (Int32.Parse d) * n |> _.ToString()
            | Div n -> (Int32.Parse d) / n |> _.ToString()
            | Permute(away, toward) -> d.Replace(away.ToString(), toward.ToString())

        let v = v.TrimStart('0')
        if String.IsNullOrWhiteSpace(v) then "0" else v

    evalNewText display

let private mkCombinations n (l: 'a list) : 'a list seq =
    let mutable combinations = List<_>()

    let rec traverse depth pool (acc: Stack<'a>) =
        if depth <> 0 then
            loop (depth - 1) pool 0 acc

    and loop depth pool index (acc: Stack<'a>) =
        if index <> (List.length pool) then
            acc.Push(pool[index])
            combinations.Add(List.ofSeq acc)
            traverse depth pool acc
            acc.Pop() |> ignore
            loop depth pool (index + 1) acc

    traverse n l (Stack<_>())
    combinations

let private computeButtonList list =
    let rec inner state list =
        match list with
        | [] -> state
        | btn :: rest ->
            let newState = applyButton state btn
            inner newState rest

    inner "0" list

let private partOne buttons =
    printfn $"computing permutations of {buttons}..."
    let combinations = mkCombinations 3 buttons

    let positiveSeqs =
        seq {
            for btnList in combinations -> (btnList |> List.map _.ToString(), Int32.Parse(computeButtonList btnList))
        }
        |> Seq.filter (fun x -> (snd x) > 0)
        |> Seq.distinctBy snd
        |> Seq.sortBy snd

    for x in positiveSeqs do
        printfn $"{String.Join(';', fst x)} -> {snd x}"

    let sumOfAll = positiveSeqs |> Seq.fold (fun state x -> state + (snd x)) 0
    printfn $"sum of all is: {sumOfAll}"
    
let private partTwo buttons =
    printfn $"computing permutations of {buttons}..."
    // TODO this exhausts its entire system memory, optimise to solve
    let combinations = (mkCombinations (List.length buttons) buttons) :?> List<Button list>
    printfn $"there's a fuckton: {combinations.Count}"
    ()

let solve (inp: string) (part: int) =
    let availableButtons =
        inp.Split(" ")
        |> Array.map (fun x -> x.Substring(1, x.Length - 2))
        |> Array.map parseButton
        |> Array.toList

    match part with
    | 1 -> partOne availableButtons
    | 2 -> partTwo availableButtons
    | _ -> raise (Exception())
