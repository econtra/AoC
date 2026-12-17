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
    
    let append6 (x : string) =
        if x = "0" then
            "6"
        else 
            x + "6"
    
    let append3 (x : string) =
        if x = "0" then
            "3"
        else 
            x + "3"

    let times9 (x : string) =
        let n = int x
        string (n * 9)

    let times6 (x : string) =
        let n = int x
        string (n * 6)

    let divideBy3 (x : string) =
        let n = int x
        string (n / 3)

    let replace1by9 (x : string) =
        x.Replace("1", "9")

    let replace0by9 (x : string) =
        x.Replace("0", "9")

    let octalRepresentation (x : string) =
        let n = int x
        System.Convert.ToString(n, 8)

    let deleteLast (x : string) =
        if x.Length > 1 then
            x.Substring(0, x.Length - 1)
        else
            "0"

    // make function that takes int from 0 to 8 and a string. returns one of the above functions (based on the int input) applied to the str
    let applyFunction (index : int) (x : string) =
        match index with
        | 0 -> append6 x
        | 1 -> append3 x
        | 2 -> times9 x
        | 3 -> times6 x
        | 4 -> divideBy3 x
        | 5 -> replace1by9 x
        | 6 -> replace0by9 x
        | 7 -> octalRepresentation x
        | 8 -> deleteLast x
        | _ -> failwith "Index out of range"
    


    // make a list of list. each inner list is a combination of the integers from 0 to 8, of length 1, 2 or 3. e.g. [[0]; [1]; [2]; [3]; [4]; [5]; [0; 0]; [0; 1]; ...]
    let rec combinations (n : int) (length : int) : int list list =
        if length = 0 then
            [[]]
        else
            [0..n] |> List.collect (fun x -> combinations n (length - 1) |> List.map (fun xs -> x :: xs))

    let allCombinations =
        [1..3] |> List.collect (fun length -> combinations 8 length)


    allCombinations
    |> List.map (List.fold (fun acc f -> applyFunction f acc) "0")
    |> List.distinct
    |> List.sumBy (fun x -> int x)
    |> printfn "Result: %d"






    0
