namespace AOC

module Day8 =
    open System
    open Misc
    let input = 
        [|
            "Seed: abcde"
            "Password start: 60";
            "Password length: 8";
        |]
    let parse ls =
        let seed = ls |> Seq.head |> splitOn ": " |> Seq.last
        let start = ls |> Seq.skip 1 |> Seq.head |> splitOn ": " |> Seq.last |> int64
        let len = ls |> Seq.skip 2 |> Seq.head |> splitOn ": " |> Seq.last |> int
        (seed, start, len)

    let passw (seed, start, len) = 
        let l = seed |> String.length |> int64
        let step idx = if idx < l then 0L else (sqrt (0.25 + 2.0*((float idx)-(float l)+1.0)) - 0.5) |> ceil |> int64

        let prev idx =
            let n = step idx
            if n > 0L then
                let d = idx - (l+n*(n-1L)/2L)
                (2L*n-2L-d)
            else idx

        let rec original idx =
            let next = prev idx
            if next = idx then idx
            else original next

        Seq.init len (fun x -> start - 1L + int64 x) 
            |> Seq.map original
            |> Seq.map (fun i -> seed[int i])
            |> Array.ofSeq
            |> String

    let part1 = passw
    let part2 (seed, start, len) = passw (seed, start + 100000000000000L, len)
    let solve: string seq -> string = 
        timed (parse >> both (timed part1) (timed part2)) >> outputTimed

    let test = input |> solve
