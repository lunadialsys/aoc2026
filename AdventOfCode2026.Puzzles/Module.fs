namespace AdventOfCode2026

type IPuzzle = interface
    abstract member Solve: string * int -> unit
    end

module Puzzles =
    type internal Marker = interface end
    let T = typeof<Marker>.DeclaringType
