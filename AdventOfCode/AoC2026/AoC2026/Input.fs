/// Helpers for reading puzzle input files for each day.
///
/// Inputs live in the `Inputs` folder next to this project as `part1.txt` and `part2.txt`.
/// Those files are git-ignored (see the repo-wide `**.txt` rule) since puzzle input is
/// personal to each user, so paste your own input into them before running.
module Input

open System.IO

/// Directory this source file lives in, resolved at compile time.
/// Using `__SOURCE_DIRECTORY__` (rather than the current working directory)
/// means input lookup works the same whether you run via `dotnet run`,
/// from the build output folder, or while debugging in Visual Studio.
let private inputsDir = Path.Combine(__SOURCE_DIRECTORY__, "Inputs")

let private pathFor (part: int) =
    Path.Combine(inputsDir, sprintf "part%d.txt" part)

/// Reads the input for the given part (1 or 2) as an array of lines (no trailing blank line).
let readLines (part: int) : string[] =
    File.ReadAllLines(pathFor part)

/// Reads the input for the given part (1 or 2) as a single string, with trailing newline trimmed.
let readText (part: int) : string =
    (File.ReadAllText(pathFor part)).TrimEnd('\r', '\n')
