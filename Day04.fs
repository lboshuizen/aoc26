/// Day 4: Perilous Pier - shortest repeating instruction list that reprints a damaged barcode
module Day04

let parse: string seq -> string list = List.ofSeq

// p works when each residue class mod p holds at most one known colour; laziness stops at the first conflict
let fits (s: string) p =
    seq { 0 .. p - 1 }
    |> Seq.forall (fun r ->
        seq { r .. p .. s.Length - 1 }
        |> Seq.map (fun i -> s[i])
        |> Seq.filter ((<>) '?')
        |> Seq.distinct
        |> Seq.truncate 2
        |> Seq.length < 2)

let period (s: string) = seq { 1 .. s.Length } |> Seq.find (fits s)

let part1 = List.sumBy period

let part2 = String.concat "" >> period

let Solve: string seq -> _ = parse >> bothTP part1 part2
