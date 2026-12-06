module AdventOfCode2026

open AdventOfCode2026
open System
open System.IO
open System.Reflection

[<EntryPoint>]
let main args =
    let puzzleNo =
        match Array.tryItem 0 args with
        | Some x -> Int32.Parse x
        | None ->
            printfn "Must provide puzzle number as input."
            exit 0

    let part =
        match Array.tryItem 1 args with
        | Some x -> Int32.Parse x
        | None -> 1

    // mildly horrible
    let method =
        match
            (Assembly.GetAssembly typedefof<Marker>).GetTypes()
            |> Array.tryFind (fun e ->
                e.IsClass
                && e.GetCustomAttribute<PuzzleAttribute>() <> null
                && e.Name.EndsWith $"Day{puzzleNo}")
        with
        | Some x -> x.GetMethod("solve", BindingFlags.Public ||| BindingFlags.Static)
        | None ->
            printfn "Could not find puzzle... sad!"
            exit 0

    let srcPath = @"C:\src\AdventOfCode2026"

    let input =
        Path.Combine(srcPath, "input", $"day{puzzleNo}", "input1") |> File.ReadAllText

    method.Invoke(null, [| input; part |]) |> ignore

    0
