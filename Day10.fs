module Day10

let parse: string seq -> Map<int * int, char> list = splitOnEmpty >> List.map (toGrid2d >> Seq.filter (snd >> (<>) '#') >> Map.ofSeq)

let dirs = [ (0, 1); (1, 0); (0, -1); (-1, 0) ]

let step region p d = let q = p ++ d in if Map.containsKey q region then q else p

// Breadth-first distances from p to every tile of its compartment.
let distances region p =
    iterate (fun (seen, frontier, d) ->
        let fresh = frontier |> Seq.collect (fun q -> dirs |> List.map (step region q)) |> Seq.filter (flip Map.containsKey seen >> not) |> Set.ofSeq
        Set.fold (fun m q -> Map.add q (d + 1) m) seen fresh, fresh, d + 1) (Map [ p, 0 ], Set [ p ], 0)
    |> Seq.find (fun (_, f, _) -> Set.isEmpty f)
    |> fun (seen, _, _) -> seen

// Every robot is walled in with exactly one shelter: its distance map from that shelter.
let robots region =
    region |> Map.filter (fun _ -> (=) '@') |> Map.keys
    |> Seq.map (fun r -> r, distances region r |> Map.findKey (fun p _ -> region[p] = 'S') |> distances region)
    |> Array.ofSeq

let part1: Map<int * int, char> list -> int64 = List.map (robots >> Array.sumBy (fun (r, d) -> d[r]) >> int64) >> List.reduce (*)

// A* over the joint positions, packed into one number with each robot's tile index as a digit.
// The farthest robot bounds the remaining instructions.
let broadcast region =
    let rs = robots region |> Array.map (fun (r, d: Map<_, int>) ->
        let tiles = Array.ofSeq d.Keys
        let index = tiles |> Array.mapi (fun i p -> p, i) |> Map.ofArray
        index[r], dirs |> List.map (fun dir -> tiles |> Array.map (fun p -> index[step region p dir])), Array.map (fun p -> d[p]) tiles)
    let radix = rs |> Array.scan (fun m (_, _, ds: int[]) -> m * int64 ds.Length) 1L
    let digits s = Array.init rs.Length (fun i -> int (s / radix[i] % (radix[i + 1] / radix[i])))
    let pack = Array.mapi (fun i x -> int64 x * radix[i]) >> Array.sum
    let h = digits >> Array.mapi (fun i x -> let _, _, ds = rs[i] in ds[x]) >> Array.max
    let start = rs |> Array.map (fun (x, _, _) -> x) |> pack
    let moves s = let xs = digits s in List.init 4 (fun d -> xs |> Array.mapi (fun i x -> let _, ms, _ = rs[i] in ms[d][x]) |> pack)
    iterate (fun (frontier, best: Map<int64, int>) ->
        let (_, c, s) as top = Set.minElement frontier
        moves s
        |> List.filter (fun m -> best.TryFind m |> Option.forall ((<) (c + 1)))
        |> List.fold (fun (f, b) m -> Set.add (c + 1 + h m, c + 1, m) f, Map.add m (c + 1) b) (Set.remove top frontier, best))
        (Set [ h start, 0, start ], Map [ start, 0 ])
    |> Seq.pick (fun (f, _) -> let _, c, s = Set.minElement f in if h s = 0 then Some(int64 c) else None)

let part2 = List.map broadcast >> List.reduce (*)

let Solve: string seq -> _ = parse >> bothTP part1 part2
