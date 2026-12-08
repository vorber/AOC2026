namespace AOC

module Day7 =
    open System
    open Misc

    let input = 
        [|
            "A is at 10606,13707";
            "B is +17,-161 from A";
            "C is -91,+60 from D";
            "E is at 10379,13888";
            "G is +0,-0 from H";
            "SHOVEL is between F and C";
            "F is at 9960,13817";
            "D is between E and B";
        |]

    type Row = { Coefs: Map<string, int64>; Rhs: int64 }

    let row coefs rhs =
        { Coefs = coefs |> List.groupBy fst |> List.map (fun (k, cs) -> k, List.sumBy snd cs) |> List.filter (snd >> (<>) 0L) |> Map.ofList
          Rhs = rhs }

    let equations =
        let coords = splitOn "," >> Array.map Int64.Parse >> tuple
        let parseLine line =
            match line |> splitOn " " with
            | [| z; "is"; "at"; c |] ->
                let x, y = coords c
                row [z, 1L] x, row [z, 1L] y
            | [| z; "is"; d; "from"; a |] ->
                let dx, dy = coords d
                row [z, 1L; a, -1L] dx, row [z, 1L; a, -1L] dy
            | [| z; "is"; "between"; a; "and"; b |] ->
                let r = row [z, 2L; a, -1L; b, -1L] 0L in r, r
            | _ -> failwithf "Unexpected %A" line
        Seq.map parseLine >> Seq.toList >> List.unzip

    let rec gcd a b = if b = 0L then abs a else gcd b (a % b)

    let normalize r =
        let g = r.Coefs |> Map.values |> Seq.fold gcd r.Rhs
        if g = 0L || g = 1L then r
        else { Coefs = r.Coefs |> Map.map (fun _ c -> c / g); Rhs = r.Rhs / g }

    let eliminate v r p =
        match Map.tryFind v r.Coefs with
        | None -> r
        | Some c ->
            let pc = p.Coefs[v]
            let get k m = Map.tryFind k m |> Option.defaultValue 0L
            let coefs =
                Seq.append (Map.keys r.Coefs) (Map.keys p.Coefs)
                |> Seq.distinct
                |> Seq.map (fun k -> k, pc * get k r.Coefs - c * get k p.Coefs)
                |> Seq.filter (snd >> (<>) 0L)
                |> Map.ofSeq
            normalize { Coefs = coefs; Rhs = pc * r.Rhs - c * p.Rhs }

    let reduce: Row list -> Map<string, Row> =
        Map.empty
        |> List.fold (fun pivots r ->
            let reduced = pivots |> Map.fold (fun r v p -> eliminate v r p) r
            match Seq.tryHead reduced.Coefs.Keys with
            | None when reduced.Rhs = 0L -> pivots
            | None -> failwith "Inconsistent instructions"
            | Some v -> pivots |> Map.map (fun _ p -> eliminate v p reduced) |> Map.add v reduced)

    let valueOf name =
        Map.tryFind name
        >> Option.filter (_.Coefs >> Map.count >> (=) 1)
        >> Option.map (fun r -> r.Rhs / r.Coefs[name])
        >> Option.defaultValue 0L

    let locate name = equations >> tmap (reduce >> valueOf name)

    let part1 = locate "SHOVEL"
    let part2 = locate "X"

    let solve: string seq -> string = 
        timed (both (timed part1) (timed part2)) >> outputTimed

    let test = input |> solve

