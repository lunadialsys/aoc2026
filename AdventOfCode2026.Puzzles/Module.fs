namespace AdventOfCode2026

open System

[<AttributeUsage(AttributeTargets.Class)>]
[<AllowNullLiteral>]
type public PuzzleAttribute() =
    inherit Attribute()

type public Marker = class end