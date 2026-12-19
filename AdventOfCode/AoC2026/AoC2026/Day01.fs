/// Day 01: paste your puzzle inputs into Inputs\part1.txt and Inputs\part2.txt, then run
/// with argument 1 or 2 (e.g. `dotnet run -- 1`, or set it in the debug launch arguments).
///
/// To start a new day:
///   1. Comment out (or remove) the `[<EntryPoint>]` below so only one file has one.
///   2. Copy this file to e.g. Day02.fs, rename the module to Day02, and add it to
///      AoC2026.fsproj.
///   3. Paste your puzzle inputs into Inputs\part1.txt and Inputs\part2.txt.
module Day01

let part1 (input: string[]) =
    input.Length

let part2 (input: string[]) =
    input.Length

let input = System.IO.File.ReadAllLines("Inputs\\part1.txt")

[<EntryPoint>]
let main _argv =

    let hashPositions =
        input
        |> Array.mapi (fun row line ->
            line
            |> Seq.mapi (fun col c -> if c = '#' then Some(row, col) else None)
            |> Seq.choose id
            |> Seq.toList
        )
        |> Array.toList

    let squares = 
        hashPositions
        |> List.map (fun pos -> let candidates = (pos,pos) ||> List.allPairs |> List.filter (fun ((x,y1),(_,y2)) -> y1 < y2)
                                let squarescandidates = candidates |> List.filter (fun ((x,y1),(_,y2)) -> x+y2-y1 < input.Length && input[x+y2-y1][y1] = '#' && input[x+y2-y1][y2] = '#')
                                squarescandidates
                                |> List.map (fun ((x,y1),(_,y2)) -> x,y1,y2-y1)
                                )
        |> List.concat

    squares |> List.length |> printfn "Part 1: %d"

    0
