module Day09

open System.Numerics

// Shapes as bits; links[d] holds the shapes linking in direction d (up, right, down, left).
let shapes = "|-F7LJ#"
let dirs = [| (0, -1); (1, 0); (0, 1); (-1, 0) |]
let links = [| "|LJ"; "-FL"; "|F7"; "-7J" |] |> Array.map (Seq.sumBy (fun c -> 1 <<< shapes.IndexOf c))
let cost = [| 2L; 3L; 5L; 7L; 11L; 13L |]
let wall = 1 <<< 6

type Board = { W: int; H: int; D: int[] }

let parse (lines: string seq) =
    let rows = Array.ofSeq lines
    { W = rows[0].Length
      H = rows.Length
      D = rows |> Array.collect (Seq.map (fun c -> if c = '.' then wall - 1 else 1 <<< shapes.IndexOf c) >> Array.ofSeq) }

let pos b i = i % b.W, i / b.W
let next (x, y) d = let dx, dy = dirs[d] in x + dx, y + dy
let at b (x, y) = if x < 0 || y < 0 || x >= b.W || y >= b.H then wall else b.D[y * b.W + x]

// Keep shapes that link d if the neighbour can link back, and shapes that don't if it can refuse.
let revise b i =
    [ 0..3 ]
    |> List.fold (fun dom d ->
        let n, back = at b (next (pos b i) d), links[(d + 2) % 4]
        dom &&& ((if n &&& back <> 0 then links[d] else 0) ||| (if n &&& ~~~back <> 0 then ~~~links[d] else 0))) b.D[i]

let fixpoint f = iterate f >> Seq.pairwise >> Seq.find (fun (a, b) -> a = b) >> fst

let propagate = fixpoint (fun b -> { b with D = Array.init b.D.Length (revise b) })

let score b =
    b.D |> Array.mapi (fun i d -> if BitOperations.PopCount(uint d) = 1 && d <> wall then cost[BitOperations.TrailingZeroCount d] * int64 (1 + snd (pos b i) + 1000 * fst (pos b i)) else 0L) |> Array.sum

// Directions every remaining shape of a tile links to.
let forced b i = [ 0..3 ] |> List.filter (fun d -> b.D[i] <> wall && b.D[i] &&& ~~~links[d] = 0)

let isEnd b i = List.length (forced b i) = 1

let index b (x, y) = y * b.W + x

let otherEnd b a =
    iterate (fun (prev, cur) -> cur, forced b cur |> List.map (next (pos b cur) >> index b) |> List.find ((<>) prev)) (a, a)
    |> Seq.tail |> Seq.map snd |> Seq.find (isEnd b)

// Joining the two ends of a chain would close a loop that misses tiles.
let prune b =
    let cuts =
        [ 0 .. b.D.Length - 1 ]
        |> List.filter (isEnd b)
        |> List.choose (fun a -> let e = otherEnd b a in [ 0..3 ] |> List.tryFind (fun d -> next (pos b a) d = pos b e) |> Option.map (fun d -> a, d))
        |> Map.ofList
    { b with D = b.D |> Array.mapi (fun i dom -> match cuts.TryFind i with Some d -> dom &&& ~~~links[d] | None -> dom) }

let part1 = propagate >> score

let part2 = propagate >> fixpoint (prune >> propagate) >> score

let Solve: string seq -> _ = parse >> bothTP part1 part2
