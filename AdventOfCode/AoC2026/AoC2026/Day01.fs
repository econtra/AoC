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

    let rec findPosition (item: string) : int * int =
        let line = input |> Array.find (fun line -> line.StartsWith(item + " ", System.StringComparison.Ordinal))
        if line.Contains " is at " then
            let parts = line.Split([| ' '; ',' |])
            int parts.[3], int parts.[4]
        else if line.Contains " is between " then
            let parts = line.Split([| ' '; ',' |])
            let (x1,y1) = findPosition parts.[3]
            let (x2,y2) = findPosition parts.[5]
            (x1 + x2) / 2, (y1 + y2) / 2
        else if line.Contains " from " then
            let parts = line.Split([| ' '; ',' |])
            let xReference, yReference = findPosition parts.[5]
            let xOffset = int parts.[2]
            let yOffset = int parts.[3]
            xReference + xOffset, yReference + yOffset
        else
            0, 0

    let shovelPos = findPosition "SHOVEL"

    printfn "Result: %d, %d" (fst shovelPos) (snd shovelPos)

    let xPos = findPosition "X"

    printfn "Result: %d, %d" (fst xPos) (snd xPos)

    0
