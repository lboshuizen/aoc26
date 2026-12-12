module Day12

// Room name -> (recursive template, mundane layout).
let parse: string seq -> Map<char, string list * string list> =
    splitOnEmpty >> List.filter (List.isEmpty >> not) >> List.chunkBySize 3
    >> List.map (fun ([ header ] :: template :: mundane :: _) -> header[6], (template, mundane)) >> Map.ofList

let inf = System.Int64.MaxValue / 4L

// Sides N, E, S, W: the door in the middle of each, the step out through it, and the side it enters.
let door n s = [| n / 2, 0; n - 1, n / 2; n / 2, n - 1; 0, n / 2 |][s]
let out s = [| 0, -1; 1, 0; 0, 1; -1, 0 |][s]
let opposite s = (s + 2) % 4

let dijkstra next start =
    iterate (fun (frontier, dist: Map<_, int64>) ->
        let (d, v) as top = Set.minElement frontier
        next v
        |> List.filter (fun (u, w) -> dist.TryFind u |> Option.forall ((<) (d + w)))
        |> List.fold (fun (f, m) (u, w) -> Set.add (d + w, u) f, Map.add u (d + w) m) (Set.remove top frontier, dist))
        (Set [ 0L, start ], Map [ start, 0L ])
    |> Seq.find (fst >> Set.isEmpty) |> snd

// Distances between the four doors, one search per door.
let table node next =
    let from = Array.init 4 (node >> dijkstra next)
    Array2D.init 4 4 (fun a b -> from[a].TryFind(node b) |> Option.defaultValue inf)

// Door-to-door distances of a single room.
let mundane (rows: string list) =
    let n = rows.Length
    let open' (x, y) = x >= 0 && y >= 0 && x < n && y < n && rows[y][x] = '.'
    let next p = [ 0..3 ] |> List.map (out >> (++) p) |> List.filter open' |> List.map (fun q -> q, 1L)
    table (door n) next

// Only the middle child on each edge of a template opens outwards, so a block of rooms has four doors too.
let expand (rooms: Map<char, string list * string list>) (inner: Map<char, int64[,]>) =
    rooms |> Map.map (fun _ (template, _) ->
        let n = template.Length
        let at (x, y) = inner[template[y][x]]
        let next (x, y, s) =
            [ for b in 0..3 do if b <> s && (at (x, y))[s, b] < inf then (x, y, b), (at (x, y))[s, b]
              let x', y' = (x, y) ++ out s
              if x' >= 0 && y' >= 0 && x' < n && y' < n then (x', y', opposite s), 1L ]
        table (fun s -> let x, y = door n s in x, y, s) next)

let crossing expansions rooms =
    iterate (expand rooms) (rooms |> Map.map (fun _ -> snd >> mundane)) |> Seq.item (expansions + 1) |> Map.find 'T' |> fun m -> m[3, 1]

let part1 = crossing 8
let part2 _ = 0L

let Solve: string seq -> _ = parse >> bothTP part1 part2
