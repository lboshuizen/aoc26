module Day07

// A linear expression: coefficients per location plus an (x, y) constant; equations read "expression = 0".
type Expr = Map<string, float> * (float * float)

let pair (s: string) = s.Split ',' |> fun p -> float p[0], float p[1]

let equation (l: string) : Expr =
    let w = l.Split ' '
    match w[2] with
    | "at" -> Map [ w[0], 1.0 ], pair w[3] |> fun (x, y) -> -x, -y
    | "between" -> Map [ w[0], 2.0; w[3], -1.0; w[5], -1.0 ], (0.0, 0.0)
    | d -> Map [ w[0], 1.0; w[4], -1.0 ], pair d |> fun (x, y) -> -x, -y

let parse: string seq -> Expr list = Seq.map equation >> List.ofSeq

let addTerms a b =
    Map.fold (fun m k c -> let s = c + (Map.tryFind k m |> Option.defaultValue 0.0) in if abs s < 1e-9 then Map.remove k m else Map.add k s m) a b

let plug v ((ts, (kx, ky)): Expr) ((terms, (cx, cy)): Expr) : Expr =
    match Map.tryFind v terms with
    | Some c -> addTerms (Map.remove v terms) (Map.map (fun _ t -> c * t) ts), (cx + c * kx, cy + c * ky)
    | None -> terms, (cx, cy)

let eliminate (solved: Map<string, Expr>) eq =
    match Map.fold (fun e v s -> plug v s e) eq solved with
    | terms, _ when terms.IsEmpty -> solved
    | terms, (cx, cy) ->
        let p, cp = terms |> Map.toSeq |> Seq.maxBy (snd >> abs)
        let expr = Map.remove p terms |> Map.map (fun _ c -> -c / cp), (-cx / cp, -cy / cp)
        solved |> Map.map (fun _ -> plug p expr) |> Map.add p expr

let locate name = List.fold eliminate Map.empty >> Map.find name >> fun (_, (x: float, y: float)) -> $"{round x},{round y}"

let part1 = locate "SHOVEL"

let part2 = locate "X"

let Solve: string seq -> _ = parse >> bothTP part1 part2
