module Day11

// An instruction: a monotone step, its inverse, and the range of values it applies to.
let instruction (line: string) =
    let w = line.Split ' '
    let ops: (int64 -> int64) * (int64 -> int64) =
        if w[2] = "acc" then (+) (int64 w[4]), (+) (-(int64 w[4])) else (-) (int64 w[2]), (-) (int64 w[2])
    match w with
    | [| _; _; _; _; _; "if"; _; "<"; y |] -> ops, (System.Int64.MinValue, int64 y - 1L)
    | [| _; _; _; _; _; "if"; _; ">"; y |] -> ops, (int64 y + 1L, System.Int64.MaxValue)
    | _ -> ops, (System.Int64.MinValue, System.Int64.MaxValue)

let parse: string seq -> (((int64 -> int64) * (int64 -> int64)) * (int64 * int64)) list = Seq.map instruction >> List.ofSeq

let part1 = List.fold (fun a ((op, _), (lo, hi)) -> if lo <= a && a <= hi then op a else a) 2026L

// Join overlapping or touching intervals.
let merge: (int64 * int64) list -> (int64 * int64) list =
    List.sortBy fst >> List.fold (fun acc (a, b) ->
        match acc with
        | (c, d) :: rest when a <= d + 1L -> (c, max b d) :: rest
        | _ -> (a, b) :: acc) [] >> List.rev

// Walk back from 2026: values outside the guard pass unchanged, values inside come from the inverse step.
let preimage targets ((_, inv), (lo, hi)) =
    targets
    |> List.collect (fun (a, b) ->
        let x, y = inv a, inv b
        [ if a < lo then a, min b (lo - 1L)
          if b > hi then max a (hi + 1L), b
          if max (min x y) lo <= min (max x y) hi then max (min x y) lo, min (max x y) hi ])
    |> merge

let part2 = List.rev >> List.fold preimage [ 2026L, 2026L ] >> List.sumBy (fun (a, b) -> b - a + 1L)

let Solve: string seq -> _ = parse >> bothTP part1 part2
