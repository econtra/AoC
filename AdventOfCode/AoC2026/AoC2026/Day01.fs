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

    let arrayofinput = System.IO.File.ReadAllLines("Inputs\\part1.txt")

    // arrayofinput first element is "seed: abcd". save the abcd in a string variable called seed
    let seed = arrayofinput.[0].Split(':').[1].Trim()
    // next element is pw_start
    let pw_start = arrayofinput.[1].Split(':').[1].Trim() |> int
    // next is pw_length
    let pw_length = int (arrayofinput.[2].Split(':').[1].Trim())

    let min_length = pw_start + pw_length

    let unfolder (state : string * int) =
        let (pw,step) = state
        if pw.Length >  min_length+1 then None
        else
            let characters_to_copy = pw.Substring(0, step) |> Seq.rev |> Seq.toArray |> System.String
            let next_state = pw.Substring(1) + characters_to_copy,step + 1
            Some (next_state, next_state)

    let final_step = Array.unfold unfolder (seed, 1) |> Array.map fst |> Array.last

    let res = final_step.Substring(pw_start, pw_length)

    printfn "Part 1: %s" res


    0
