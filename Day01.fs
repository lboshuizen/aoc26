/// Day 1: Dusty Shed - product of the three most and least frequent IDs
module Day01

let parse: string seq -> int list = Seq.map int >> List.ofSeq

let productOf3 order = List.countBy id >> List.sortBy (snd >> order) >> List.take 3 >> List.map (fst >> int64) >> List.reduce (*)

let part1 = productOf3 (~-)

let part2 = productOf3 id

let Solve: string seq -> _ = parse >> bothTP part1 part2
