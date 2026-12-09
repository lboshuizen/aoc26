module Day09

open System.Numerics

// Shapes as bits; links[d] holds the shapes linking in direction d (up, right, down, left).
let shapes = "|-F7LJ#"
let dirs = [| (0, -1); (1, 0); (0, 1); (-1, 0) |]
let links = [| "|LJ"; "-FL"; "|F7"; "-7J" |] |> Array.map (Seq.sumBy (fun c -> 1 <<< shapes.IndexOf c))
let cost = [| 2L; 3L; 5L; 7L; 11L; 13L |]
let wall = 1 <<< 6

let parse: string seq -> int[,] = Seq.map (Seq.map (fun c -> if c = '.' then wall - 1 else 1 <<< shapes.IndexOf c)) >> array2D

let next (x, y) d = let dx, dy = dirs[d] in x + dx, y + dy
let at (b: int[,]) (x, y) = if x < 0 || y < 0 || y >= Array2D.length1 b || x >= Array2D.length2 b then wall else b[y, x]

// Keep shapes that link d if the neighbour can link back, and shapes that don't if it can refuse.
let revise b p =
    [ 0..3 ]
    |> List.fold (fun dom d ->
        let n, back = at b (next p d), links[(d + 2) % 4]
        dom &&& ((if n &&& back <> 0 then links[d] else 0) ||| (if n &&& ~~~back <> 0 then ~~~links[d] else 0))) (at b p)

let fixpoint f = iterate f >> Seq.pairwise >> Seq.find (fun (a, b) -> a = b) >> fst

let propagate = fixpoint (fun b -> b |> Array2D.mapi (fun y x _ -> revise b (x, y)))

let score: int[,] -> int64 =
    Array2D.mapi (fun y x d -> if BitOperations.PopCount(uint d) = 1 && d <> wall then cost[BitOperations.TrailingZeroCount d] * int64 (1 + y + 1000 * x) else 0L)
    >> Seq.cast<int64> >> Seq.sum

// Directions every remaining shape of a tile links to.
let forced b p = [ 0..3 ] |> List.filter (fun d -> at b p <> wall && at b p &&& ~~~links[d] = 0)

let isEnd b p = List.length (forced b p) = 1

let otherEnd b a =
    iterate (fun (prev, cur) -> cur, forced b cur |> List.map (next cur) |> List.find ((<>) prev)) (a, a)
    |> Seq.tail |> Seq.map snd |> Seq.find (isEnd b)

// Joining the two ends of a chain would close a loop that misses tiles.
let prune b =
    b |> Array2D.mapi (fun y x dom ->
        if not (isEnd b (x, y)) then dom
        else
            let e = otherEnd b (x, y)
            [ 0..3 ] |> List.tryFind (fun d -> next (x, y) d = e) |> Option.fold (fun dom d -> dom &&& ~~~links[d]) dom)

let part1 = score

let part2 = fixpoint (prune >> propagate) >> score

let Solve: string seq -> _ = parse >> propagate >> bothTP part1 part2
