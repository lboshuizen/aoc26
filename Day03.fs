/// Day 3: Foggy Forest - count squares with a tree on every corner
module Day03

open System.Collections.Generic

let parse: string seq -> (int * int)[] = toGrid2d >> Seq.filter (snd >> (=) '#') >> Seq.map fst >> Array.ofSeq

// Of a square's four edges, exactly one points right and not up (dx > 0, dy >= 0); it runs from a tree
// to a later one in row-major order. Rotating that edge by 90 degrees gives (dy, -dx), and the square
// closes when both rotated corners are trees, so each square is counted once.
let squares keep (trees: (int * int)[]) =
    let tree = HashSet trees
    let from i =
        let x1, y1 = trees[i]
        trees[i + 1 ..]
        |> Array.sumBy (fun (x2, y2) ->
            let dx, dy = x2 - x1, y2 - y1
            if dx > 0 && keep dy && tree.Contains(x1 + dy, y1 - dx) && tree.Contains(x2 + dy, y2 - dx) then 1 else 0)
    Array.Parallel.init trees.Length from |> Array.sum

let part1 = squares ((=) 0)

let part2 = squares (fun _ -> true)

let Solve: string seq -> _ = parse >> bothTP part1 part2
