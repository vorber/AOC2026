namespace AOC

module Day9 =
    open Misc

    let input =
        [|
            ".........."
            ".|.F..|..."
            "..|....-.."
            "...L.F-..J"
            "L...#...-."
            ".....-...|"
            "..7#L..|.."
            "|........."
            "..||..-.-."
            ".........."
        |]

    type Direction = Up | Down | Left | Right
    type Grid = Map<int * int, Set<char>>

    let connections =
        [
            '|', set [Up; Down]
            '-', set [Left; Right]
            'F', set [Down; Right]
            '7', set [Down; Left]
            'L', set [Up; Right]
            'J', set [Up; Left]
            '#', Set.empty
        ]
        |> Map.ofList

    let neighbors (x,y) =
        [
            Up, Down, (x, y-1)
            Down, Up, (x, y+1)
            Left, Right, (x-1, y)
            Right, Left, (x+1, y)
        ]

    let connects direction shape = Map.find shape connections |> Set.contains direction

    let parse =
        let allTraces = "|-F7LJ" |> Set.ofSeq
        Seq.mapi (fun y line -> line |> Seq.mapi (fun x c -> (x,y), if c = '.' then allTraces else Set.singleton c))
        >> Seq.collect id
        >> Map.ofSeq

    let prune (grid: Grid) =
        grid
        |> Map.map (fun position candidates ->
            candidates
            |> Set.filter (fun shape ->
                neighbors position
                |> List.forall (fun (direction, opposite, neighborPosition) ->
                    grid
                    |> Map.tryFind neighborPosition
                    |> Option.defaultValue (Set.singleton '#')
                    |> Set.exists (fun neighborShape -> connects direction shape = connects opposite neighborShape))))

    let rec propagate grid =
        let next = prune grid
        if next |> Map.exists (fun _ candidates -> Set.isEmpty candidates) then
            failwith "The board has contradictory traces"
        elif next = grid then next
        else propagate next

    let cost =
        let shapeCost = Map.ofList ['|', 2L; '-', 3L; 'F', 5L; '7', 7L; 'L', 11L; 'J', 13L; '#', 0L]
        Map.toSeq >> Seq.sumBy (fun ((x,y), candidates) ->
            match Set.toList candidates with
            | [shape] -> shapeCost[shape] * (1L + int64 y + 1000L * int64 x)
            | _ -> 0L)

    let part1 = propagate >> cost

    let pruneLoops (grid: Grid) =
        let traceCount = grid |> Map.filter (fun _ cs -> cs <> Set.singleton '#') |> Map.count
        let required =
            grid
            |> Map.map (fun position candidates ->
                neighbors position
                |> List.choose (fun (direction, _, neighborPosition) ->
                    if Set.forall (connects direction) candidates then Some neighborPosition
                    else None))

        let rec walk previous current length =
            match required[current] |> List.filter ((<>) previous) with
            | [next] -> walk current next (length + 1)
            | _ -> current, length

        grid
        |> Map.map (fun position candidates ->
            match required[position] with
            | [first] ->
                let last, length = walk position first 2
                if length = traceCount then candidates
                else
                    match neighbors position |> List.tryFind (fun (_, _, p) -> p = last) with
                    | Some (direction, _, _) -> candidates |> Set.filter (connects direction >> not)
                    | None -> candidates
            | _ -> candidates)

    let rec deduce grid =
        let stable = propagate grid
        let next = pruneLoops stable

        if next <> stable then deduce next
        else
            let unresolved =
                next |> Map.toSeq |> Seq.filter (fun (_, cs) -> Set.count cs > 1) |> Seq.length
            if unresolved > 0 then
                failwithf "Deductions stalled with %d unresolved cells" unresolved
            next

    let part2 = deduce >> cost

    let solve: string seq -> string =
        timed (parse >> both (timed part1) (timed part2)) >> outputTimed

    let test = input |> solve

