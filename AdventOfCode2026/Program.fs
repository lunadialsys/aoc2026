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

    let puz =
        match
            (Assembly.GetAssembly Puzzles.T).GetTypes()
            |> Array.tryFind (fun e -> e.IsClass && e.Name = $"Day{puzzleNo}")
        with
        | Some x -> Activator.CreateInstance x :?> IPuzzle
        | None ->
            printfn "Could not find puzzle... sad!"
            exit 0

    let srcPath = @"C:\src\AdventOfCode2026"
    
    let input = Path.Combine(srcPath, "input", $"day{puzzleNo}", "input1")
                |> File.ReadAllText
    puz.Solve(input, part)
    
    0
