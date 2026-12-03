namespace AOC
module Day3 =
    open Misc
    let input = 
        [|
            "#.###";
            ".##.#";
            "##.##";
            ".#.#.";
            ".##.#";
        |]

    let parseInput = List.ofSeq >> List.map (Seq.map ((=) '#') >> List.ofSeq)

    let countSquares extraFilter (grid:list<list<bool>>) =
        let treesInRow r = List.mapi (curry id) >> List.filter snd >> List.map (fun (i,_) -> (r,i))
        let allTrees = List.mapi treesInRow >> List.concat
        let hasSquare ((x1,y1), (x2,y2)) =
            let oob v = v < 0 || v >= List.length grid
            let dx = x2-x1
            let dy = y2-y1
            let (x3,y3) = (x2-dy,y2+dx)
            let (x4,y4) = (x1-dy,y1+dx)
            if (dx=0 && dy=0) || (extraFilter dx dy) || oob x3 || oob x4 || oob y3 || oob y4 then false else
                grid[x3][y3] && grid[x4][y4] 
        let allSquares = allTrees >> dup >> uncurry List.allPairs >> List.filter hasSquare >> List.length >> flip (/) 4

        allSquares grid

    let part1 = countSquares (fun dx dy -> dx <> 0 && dy <> 0)
    let part2 = countSquares (fun _ _ -> false)
    let solve: string seq -> string = 
        parseInput >> both part1 part2 >> output

    let test = input |> solve
