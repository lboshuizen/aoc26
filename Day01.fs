module Day01

let parse: string seq -> string list = List.ofSeq

let part1 = List.length

let part2 _ = 0

let Solve: string seq -> _ = parse >> bothTP part1 part2
