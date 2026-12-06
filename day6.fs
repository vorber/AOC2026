namespace AOC

module Day6 =
    open Misc
    let input = 
        [|
            "7-8";
            "6-9,8";
            "1-4,6";
            "5-7,6,2";
            "9-2,4";
            "3-1";
            "8-3";
         |]

    let connections (input: string seq) =
        input
        |> Seq.map (splitOn "-" >> tuple >> tmap2 int (splitOn "," >> Seq.map int))
        |> Seq.collect ( fun (a, bs) ->
            bs |> Seq.map (fun b -> seq { yield (a, b); yield (b, a) }))
        |> Seq.collect id
        |> Seq.distinct
        |> Seq.groupBy fst
        |> Map.ofSeq
        |> Map.map (fun _ vs -> vs |> Seq.map snd |> Seq.toList)

    let onion cs =
        let peel cs =
            let outer = cs |> Map.filter (fun _ vs -> List.length vs < 4)
            let inner = flip Map.containsKey outer >> not
            cs 
            |> Map.filter (fun k _ -> inner k)
            |> Map.map (fun _ vs -> vs |> List.filter inner)
        let next = peel cs in
        if Map.count cs <= 1 then None else Some(next, next)
    
    let part1 = 
        connections 
        >> Seq.unfold onion
        >> Seq.last >> Map.keys >> Seq.head

    let part2 input =
        let cs = input |> connections
        let size = cs |> Seq.unfold onion |> Seq.length |> (*) 2
        let corners = cs |> Map.filter (fun _ vs -> List.length vs = 2) |> Map.keys |> Seq.toList
        let distance a b = 
            (Set.singleton a)
            |> Seq.unfold (fun visited ->
                if Set.contains b visited then None
                else
                    let reachable = cs |> Map.filter (fun k _ -> Set.contains k visited) |> Map.values |> Seq.collect id |> Set.ofSeq
                    let next = Set.difference reachable visited
                    if Set.isEmpty next then None
                    else Some(next, Set.union visited next)
            ) 
            |> Seq.length
        let origin =
            corners
            |> List.tryFind (fun c ->
                let d1 = distance c 1
                let d2 = distance c 2
                let d3 = distance c 3
                77 - d1 = 88 - d2 && 77 - d1 = 91 - d3)
            |> Option.defaultValue 4

        //2 more corners
        let (x, y) = corners |> List.filter (fun c -> distance origin c = size) |> List.toArray |> tuple

        let edgeDistance c =
            let d = distance origin c
            (d + distance x c - size)/2, (d + distance y c - size)/2

        let (cx_1, cy_1) = edgeDistance 1
        let (cx_2, cy_2) = edgeDistance 2
        let (cx_3, cy_3) = edgeDistance 3
        let (cx_2026, cy_2026) = edgeDistance 2026

        if 47-cx_1 = 29-cx_2 && 29-cx_2 = 56-cx_3 then (cx_2026 + 47-cx_1, cy_2026 + 30-cy_1)
        else (cy_2026 + 47 - cy_1, cx_2026 + 30 - cx_1) 

    let solve: string seq -> string = 
        timed (both (timed part1) (timed part2)) >> outputTimed

    let test = input |> solve
