/// Day 2: Fulminating Farmland - distance along a repeating roygbv waypoint cycle
module Day02

let parse: string seq -> int list = String.concat "" >> Seq.map "roygbv".IndexOf >> List.ofSeq

let dist pos t = (t - pos + 5) % 6 + 1

let part1 = List.fold (fun (pos, d) t -> t, d + int64 (dist pos t)) (0, 0L) >> snd

// Greedy: from pos, the same colour moves 6, the previous colour 5, and so on down to 1
let part2 program =
    let rec go pos counts d =
        match [ 0..5 ] |> List.map (fun k -> (pos - k + 6) % 6) |> List.tryFind (fun c -> Map.tryFind c counts > Some 0) with
        | None -> d
        | Some t -> go t (Map.change t (Option.map minus1) counts) (d + int64 (dist pos t))
    go 0 (List.countBy id program |> Map.ofList) 0L

let Solve: string seq -> _ = parse >> bothTP part1 part2
