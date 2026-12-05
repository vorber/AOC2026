namespace AOC

module Day5 =
    open Misc
    open System
    let input = 
        [|"[9] [*9] [/2] [1->9] [oct] [bksp]"|]

    let parse s =
        let rec digits n = if n=0 then [] else digits (n/10) @ [n%10]
        let number digits = digits |> List.reduce (fun a b -> a*10+b)
        let parseOp op =
            match op with
            | s when String.length s = 1 -> ((*) 10) >> (+) (int s)
            | s when s[0]='*' -> (*) (int s[1..])
            | s when s[0]='/' -> flip (/) (int s[1..])
            | s when s[1..2]="->" -> string >> _.Replace(s[0], s[3]) >> int
            | "oct" -> fun current -> Convert.ToString(current,8) |> int
            | "bksp" -> flip (/) 10
            | _ -> failwithf "can't parse %A" op
        let ops = s |> Seq.head |> splitOn "] [" |> Seq.map _.Replace("[", "").Replace("]","")
        ops
        |> Seq.map parseOp

    let part1 buttons =
        let next reached =
            (reached, buttons)
            ||> Seq.allPairs
            |> Seq.map (fun (c,op) -> op c)
            |> Set.ofSeq

        [|0;|] 
            |> next
            |> Seq.map (print "1 %A")
            |> next
            |> Seq.map (print "2 %A")
            |> next
            |> Seq.map (print "3 %A")
            |> Seq.sum

    let part2 _ = 0

    let solve: string seq -> string = 
        parse >> both part1 part2 >> output

    let test = input |> solve
