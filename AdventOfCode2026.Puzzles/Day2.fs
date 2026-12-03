namespace AdventOfCode2026

open System
open System.Collections.Generic
open System.Text

type Waypoint =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet

type Day2() =
    let charToWaypoint x =
        match x with
        | 'r' -> Red
        | 'o' -> Orange
        | 'y' -> Yellow
        | 'g' -> Green
        | 'b' -> Blue
        | 'v' -> Violet
        | _ -> raise (Exception())
        
    let waypointToChar x =
        match x with
        | Red -> 'r'
        | Orange -> 'o'
        | Yellow -> 'y'
        | Green -> 'g'
        | Blue -> 'b'
        | Violet -> 'v'
    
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
        
    member this.PartTwo (inp : string) =
        let inp = inp.Trim().ToCharArray()
        
        // evaluate the colour distance from one arbitrary colour to another
        // the infinite tape is imaginary this time!
        let colourDistance src dst =
            let seqOffset = match src with
                            | Red -> 0
                            | Orange -> 1
                            | Yellow -> 2
                            | Green -> 3
                            | Blue -> 4
                            | Violet -> 5
            let rec step n =
                let s = [ Red; Orange; Yellow; Green; Blue; Violet ]
                let item = List.item ((seqOffset + n) % s.Length) s                
                if item = dst then
                    n
                else
                    step (n+1)
            step 1
            
        let inputBuckets = Dictionary<Waypoint, int>()
        let getBucketCountFor colour =
            match inputBuckets.TryGetValue(colour) with
            | true, i -> i
            | false, _ -> 0
        
        // populate the input buckets with every colour in the input data
        for i in inp |> Array.map charToWaypoint do
            inputBuckets[i] <- (getBucketCountFor i) + 1
                
        let mutable nowPosition = Red
        let outputTape = StringBuilder()
        
        // all of the colours in order
        let allColours = seq { Red; Orange; Yellow; Green; Blue; Violet }
        
        let rec findMaxDistance distanceAcc =
            // partially apply colourDistance from our current colour position
            let toDistance = colourDistance nowPosition
            // for all the colours, find the ones we still have available,
            // then calculate all distances and sort by longest 
            let longest = allColours
                          |> Seq.filter (fun x -> (getBucketCountFor x) > 0)
                          |> Seq.map (fun x -> (x, toDistance x))
                          |> Seq.sortByDescending snd
                          |> Seq.tryHead
            match longest with
            | None -> distanceAcc // we're done
            | Some(longColour, colDistance) ->
                // our new position is the colour we found
                nowPosition <- longColour
                // consume the colour
                inputBuckets[longColour] <- inputBuckets[longColour] - 1
                // add the output to the tape
                outputTape.Append (waypointToChar longColour) |> ignore
                // ...and we go again!
                findMaxDistance(distanceAcc + colDistance)
        
        let maxDistance = findMaxDistance(0)
        printfn $"evaluated tape is: {outputTape.ToString()}"
        printfn $"max distance is: {maxDistance}"
    
    interface IPuzzle with
        member this.Solve(inp, part) =
            match part with
            | 1 -> this.PartOne inp
            | 2 -> this.PartTwo inp
            | _ -> raise (Exception())
