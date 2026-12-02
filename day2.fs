namespace AOC

module Day2 =
    open Misc
    let input = 
        [| 
            "obbvb";
            "rybryb";
            "vrvbvg";
        |]

    let part1 = 
        let dist a b = if a < b then b-a else 6+b-a
        let pos c = match c with | 'r' -> 0 | 'o' -> 1 | 'y' -> 2 | 'g' -> 3 | 'b' -> 4 | 'v' -> 5 | _ -> failwith "unexpected"
        Seq.append ['r'] >> Seq.map pos >> Seq.pairwise >> Seq.map (uncurry dist) >> Seq.sum

    let part2 input = 
        let counts=input |> Seq.countBy id |> Map.ofSeq
        let actualize = Seq.filter (flip Map.containsKey counts)
        let loops = Seq.map (flip Map.find counts) >> Seq.sumBy (fun x -> 6*(x-1))
        let (a,b) = "rvbgyo" |> actualize |> both part1 loops
        a+b

    let solve: string seq -> string = 
        Seq.head >> both part1 part2 >> output

    let test = input |> solve
