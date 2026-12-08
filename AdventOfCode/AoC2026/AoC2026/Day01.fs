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

[<EntryPoint>]
let main _argv =
    printfn "Day 01"

    let listofinput = System.IO.File.ReadAllLines("Inputs\\part1.txt")



    let result = listofinput
                 |> Array.countBy id
                 |> Array.sortByDescending snd
                 |> Array.take 3
                 |> Array.fold (fun acc (key, _) -> acc * int key) 1


    printfn "Part 1: %d" (result)


    let result2 = listofinput
                  |> Array.countBy id
                  |> Array.sortBy snd
                  |> Array.take 3
                  |> Array.fold (fun acc (key, _) -> acc * int key) 1

    printfn "Part 2: %d" (result2)

    0
