namespace AdventOfCode2026

open System
open System.Collections.Generic

type Day1() =
    interface IPuzzle with
        member this.Solve(inp, part) =
            let split = inp.Split "\n"
                        |> Array.filter (fun x -> String.IsNullOrWhiteSpace(x.Trim()) = false)
                        |> Array.map Int32.Parse
            
            let sortArray (x : int array, y : ('a*'b -> 'b) -> (int*int) array -> (int*int) array) =
                let frequencies =
                    let m = Dictionary<int, int>()
                    for i in x do
                        let cv = match m.TryGetValue(i) with
                                 | true, i -> i
                                 | _ -> 0
                        m[i] <- cv + 1
                    m
                Array.map (fun y -> (y, frequencies[y])) x
                |> Array.distinct
                |> y snd

            let results = match part with
                          | 1 -> sortArray(split, Array.sortByDescending)
                          | 2 -> sortArray(split, Array.sortBy)
                          | _ -> raise (Exception())
            let (fst,_), (snd,_), (thd,_) = results[0], results[1], results[2]
            printfn $"{fst * snd * thd}"

            ()
