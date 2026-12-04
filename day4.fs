namespace AOC

module Day4 = 
    open Misc
    let input = 
        [|
            "rgbrgbrgbr";
            "?rv";
            "o??v???y";
            "??bg?v??";
            "??b?????";
            "???";
        |]

    let shortest s =
        let everyNth n from = Seq.indexed >> Seq.choose (fun (i,e) -> if i%n=from then Some(e) else None)
        let check l =
            let uniqueHits from = everyNth l from >> Seq.distinct >> Seq.except ['?'] >> Seq.length
            Seq.init l id |> Seq.map (flip uniqueHits s) |> Seq.forall ((>=)1)
        Seq.init (Seq.length s) ((+)1) |> Seq.find check

    let part1 = Seq.sumBy shortest
    let part2 = Seq.concat >> shortest

    let solve: string seq -> string = 
        both part1 part2 >> output

    let test = input |> solve
