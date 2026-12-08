module Day08

let parse: string seq -> string * int64 * int64 =
    Seq.map (fun (l: string) -> l.Split(": ")[1]) >> List.ofSeq >> fun l -> l[0], int64 l[1], int64 l[2]

// Step n appends the letters at positions n .. 2n-1 reversed; position len + k copies 2n - k.
let source l0 i =
    let m = i - l0
    let n0 = int64 (sqrt (8.0 * float m + 1.0) - 1.0) / 2L
    let n = [ n0 - 1L .. n0 + 2L ] |> List.find (fun n -> n * (n + 1L) / 2L >= m)
    2L * n - (m - (n - 1L) * n / 2L)

let letter (seed: string) i =
    let l0 = int64 seed.Length
    iterate (source l0) i |> Seq.find ((>=) l0) |> fun j -> seed[int j - 1]

let password offset (seed, start, len) = System.String [| for i in start + offset .. start + offset + len - 1L -> letter seed i |]

let part1 = password 0L

let part2 = password 100000000000000L

let Solve: string seq -> _ = parse >> bothTP part1 part2
