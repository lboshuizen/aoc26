/// Day 2: Fulminating Farmland - distance along a repeating roygbv waypoint cycle
module Day02

let parse: string seq -> int list = String.concat "" >> Seq.map "roygbv".IndexOf >> List.ofSeq

let dist pos t = (t - pos + 5) % 6 + 1

let part1 = List.fold (fun (pos, d) t -> t, d + dist pos t) (0, 0) >> snd

// Greedy drains each colour fully, walking backwards from red: r, v, b, g, y, o.
// Every move costs 6 except the colour switches, which together walk back from red
// to the lowest non-red colour present.
let part2 program =
    let n = 6 * List.length program
    match List.filter ((<>) 0) program with
    | [] -> n
    | rest -> n - (6 - List.min rest)

let Solve: string seq -> _ = parse >> bothTP part1 part2
