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
    
    let charToInt (a : char) = match a with
                                  | 'r' -> 0
                                  | 'o' -> 1
                                  | 'y' -> 2
                                  | 'g' -> 3
                                  | 'b' -> 4
                                  | 'v' -> 5
                                  | _ -> failwith "invalid char"

    let distanceMoved (x,y) = (y - x + 5) % 6 + 1
                            

    let program = input
                  |> Array.exactlyOne
                  |> Seq.map charToInt
                  |> Seq.append [0]

    let res1 = program |> Seq.pairwise
                       |> Seq.sumBy distanceMoved


    let counts = program |> Seq.countBy id
                         |> Seq.sortBy fst
              
    let fullLapsDistance = counts |> Seq.map snd
                                  |> Seq.sumBy (fun x -> (x - 1) * 6)

    let nonFullLapsDistance = counts |> Seq.map fst
                                     |> Seq.tail
                                     |> Seq.sortDescending
                                     |> Seq.append [0]
                                     |> Seq.pairwise
                                     |> Seq.sumBy distanceMoved
                             

    let total = fullLapsDistance + nonFullLapsDistance


    0
