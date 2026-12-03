namespace AdventOfCode2026

open System

type Waypoint =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet

type Day2() =
    member this.PartOne (inp : string) =
        // set up a sequence consisting of our input
        let inputSeq =
            inp.Trim().ToCharArray()
            |> Array.toList
            |> Seq.unfold (function
                | 'r' :: tl -> Some(Red, tl)
                | 'o' :: tl -> Some(Orange, tl)
                | 'y' :: tl -> Some(Yellow, tl)
                | 'g' :: tl -> Some(Green, tl)
                | 'b' :: tl -> Some(Blue, tl)
                | 'v' :: tl -> Some(Violet, tl)
                | _ -> None)

        // create a looping sequence of [r,o,y,g,b,v]
        // this will be our tape that our robot will move through
        let tapeSequence =
            Seq.initInfinite (fun idx ->
                let s = [ Red; Orange; Yellow; Green; Blue; Violet ]
                List.item (idx % s.Length) s)
        
        // this IEnumerator's position is our robot's current position
        let tapeEnum = tapeSequence.GetEnumerator()
        
        // advance the tape once, so we are starting on red:
        tapeEnum.MoveNext() |> ignore
        
        let distanceToNextColour (dst : Waypoint) =
            let rec step n =
                tapeEnum.MoveNext() |> ignore
                if tapeEnum.Current = dst then
                    n
                else
                    step (n+1)
            step 1
        
        // aggregate all of the distance travelled during the sequence of input:
        let totalDistance = inputSeq |> Seq.fold (fun acc x -> acc + (distanceToNextColour x)) 0
        printfn $"{totalDistance}"
    
    interface IPuzzle with
        member this.Solve(inp, part) =
            match part with
            | 1 -> this.PartOne inp
            | _ -> raise (Exception())

            ()
