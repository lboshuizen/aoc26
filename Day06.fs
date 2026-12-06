module Day06

let parse: string seq -> Map<int, int list> =
    Seq.collect (fun (l: string) ->
        let p = l.Split '-'
        p[1].Split ',' |> Seq.map int |> Seq.collect (fun b -> [ int p[0], b; b, int p[0] ]))
    >> Seq.groupBy fst
    >> Seq.map (fun (k, es) -> k, es |> Seq.map snd |> Seq.distinct |> List.ofSeq)
    >> Map.ofSeq

let distances (g: Map<int, int list>) start =
    let step (dist: Map<int, int>, frontier, d) =
        let next = frontier |> List.collect (fun v -> g[v]) |> List.distinct |> List.filter (dist.ContainsKey >> not)
        List.fold (fun m v -> Map.add v (d + 1) m) dist next, next, d + 1
    iterate step (Map [ start, 0 ], [ start ], 0) |> Seq.find (fun (_, f, _) -> List.isEmpty f) |> fun (dist, _, _) -> dist

let layout g =
    let a = g |> Map.findKey (fun _ ns -> List.length ns = 2) |> distances g
    let side = Seq.max a.Values / 2
    let b = g |> Map.findKey (fun v ns -> List.length ns = 2 && a[v] = side) |> distances g
    a |> Map.map (fun v da -> let x = (da - b[v] + side) / 2 in x, da - x)

let part1 g =
    let pos = layout g
    let mid = pos.Values |> Seq.map fst |> Seq.max |> flip (/) 2
    pos |> Map.findKey (fun _ p -> p = (mid, mid))

let orientations =
    iterate ((>>) (fun (x, y) -> -y, x)) id |> Seq.take 4 |> Seq.collect (fun r -> [ r; r >> fun (x, y) -> y, x ])

let place anchors light g =
    let pos = layout g
    let i0, (tx, ty) = List.head anchors
    let at r i = let x, y = r (fst pos[i] - fst pos[i0], snd pos[i] - snd pos[i0]) in x + tx, y + ty
    orientations |> Seq.find (fun r -> anchors |> List.forall (fun (i, t) -> at r i = t)) |> flip at light

let part2 = place [ 1, (47, 30); 2, (29, 59); 3, (56, 35) ] 2026 >> fun (x, y) -> $"{x},{y}"

let Solve: string seq -> _ = parse >> bothTP part1 part2
