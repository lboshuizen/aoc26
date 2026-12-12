open System
open System.IO

let readInput (d: int) =
    let t = if Environment.GetCommandLineArgs() |> Array.contains "t" then "t" else ""
    let p = Path.Combine(__SOURCE_DIRECTORY__, "..", "inputs", $"day{d}{t}.txt")
    File.ReadLines(p) |> List.ofSeq

let (p1, t1), (p2, t2) = Day12.Solve (readInput 12)
printfn "part1: %A (%dms)\npart2: %A (%dms)" p1 t1 p2 t2
