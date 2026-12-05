/// Day 5: Rhythmic Factory - numbers reachable on a microwave with odd buttons
module Day05

open System.Text.RegularExpressions

let octal = Seq.unfold (fun v -> if v = 0 then None else Some(v % 8, v / 8)) >> Seq.mapi (fun i d -> d * pown 10 i) >> Seq.sum

let button (b: string) =
    match b with
    | "oct" -> octal
    | "bksp" -> flip (/) 10
    | _ when b.StartsWith "*" -> (*) (int b[1..])
    | _ when b.StartsWith "/" -> flip (/) (int b[1..])
    | _ when b.Contains "->" -> let p = b.Split "->" in string >> String.replace [ p[0] ] p[1] >> int
    | _ -> function 0 -> int b | v -> int (string v + b)

let parse: string seq -> (int -> int) list =
    String.concat " " >> fun s -> [ for m in Regex.Matches(s, @"\[([^\]]+)\]") -> button m.Groups[1].Value ]

// Breadth-first by press count; each state is (seen, newly found), and only new values are expanded
let reachable depth buttons =
    let step (seen, frontier) =
        let next = (frontier |> Seq.collect (fun v -> buttons |> List.map ((|>) v)) |> Set.ofSeq) - seen
        seen + next, next
    iterate step (Set.singleton 0, Set.singleton 0)
    |> Seq.tail
    |> Seq.truncate depth
    |> Seq.takeWhile (snd >> Set.isEmpty >> not)
    |> Seq.last
    |> fst

// A press that would exceed four digits does nothing
let capped b v = let r = b v in if r > 9999 then v else r

let part1 = reachable 3 >> Seq.sum

let part2 = List.map capped >> reachable System.Int32.MaxValue >> Seq.sum

let Solve: string seq -> _ = parse >> bothTP part1 part2
