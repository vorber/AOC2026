namespace AOC

module Day1 =
    open AOC.Misc

    let input = 
        [| "57"; "57"; "55"; "57"; "76"; "78"; "57"; "45"; "43"; "78"; "43"; "76"; "43"; "78"; "57"; "45"; "57"; "76"; "43"; "43"; "76"; |]

    let f sort =
        Seq.countBy id >> sort snd >> Seq.map fst
        >> Seq.take 3
        >> Seq.reduce (*)

    let part1 = f Seq.sortByDescending
    let part2 = f Seq.sortBy

    let solve: string seq -> string = 
        Seq.map int >> both part1 part2 >> output

    let test = input |> solve
