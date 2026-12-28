// Formats cases with the build of the tree this file was copied into. `cases.fsx` runs it.
//
//   dotnet fsi run.fsx <list of case paths> <output>              what each case formats to
//   dotnet fsi run.fsx <list of case paths> <output> <pieces>     which pieces each case notices
#r "artifacts/bin/Fantomas.Core.SnapshotTests/debug/Fantomas.FCS.dll"
#r "artifacts/bin/Fantomas.Core.SnapshotTests/debug/Fantomas.Core.dll"
#r "artifacts/bin/Fantomas.Core.SnapshotTests/debug/Fantomas.EditorConfig.dll"
#r "artifacts/bin/Fantomas.Core.SnapshotTests/debug/Fantomas.Core.SnapshotTests.dll"

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Reflection
open Fantomas.Core
open Fantomas.Core.SnapshotTests

// A failing `Debug.Assert` ends the process. Make it an exception, which is an outcome.
Trace.Listeners.Clear()

Trace.Listeners.Add
    { new TraceListener() with
        member _.Write(_: string) : unit = ()
        member _.WriteLine(_: string) : unit = ()

        member _.Fail(message: string, detail: string) : unit =
            failwith $"Assertion failed. %s{message} %s{detail}"
    }
|> ignore

/// What a case formats to, merged and for each define combination, since the golds hold both. An
/// exception is an outcome like any other.
let outcome (path: string) : string =
    try
        // `Case.read` combines with `cases/`, which leaves an absolute path as it is.
        let case: Case.Case = Case.read path

        let formatted: Formatting.Formatted =
            Formatting.formatEach case.Config case.IsSignature case.Source

        // A NUL is in no source, so two different results never read the same.
        [
            formatted.Merged
            for each in formatted.Combinations do
                String.concat " " each.Defines
                each.Code
        ]
        |> String.concat "\000"
    with ex ->
        let ex: exn =
            match ex with
            | :? AggregateException as many -> many.GetBaseException()
            | ex -> ex

        $"%s{ex.GetType().Name}: %s{ex.Message}"

let arguments: string array = fsi.CommandLineArgs[1..]
let cases: string array = File.ReadAllLines arguments[0]
let output: string = arguments[1]

if arguments.Length = 2 then
    let lines: string array =
        cases
        |> Array.map (fun (path: string) -> Convert.ToBase64String(Text.Encoding.UTF8.GetBytes(outcome path)))

    File.WriteAllLines(output, lines)
else

    // `Switches` only exists in the tree with the pieces, so it is reached by name.
    let switches: Type = typeof<FormatConfig>.Assembly.GetType("Switches", true)

    let field (name: string) : PropertyInfo =
        switches.GetProperty(name, BindingFlags.Static ||| BindingFlags.Public)

    let active: PropertyInfo = field "off"
    let calls: PropertyInfo = field "calls"
    let reached: HashSet<int> = field("reached").GetValue null :?> HashSet<int>
    let pieceCount: int = int arguments[2]

    let isNew (line: string) : bool =
        line.StartsWith("+", StringComparison.Ordinal)

    /// The outcome with everything on, and the pieces the printer went through to get it.
    let baseline (path: string) : string * int array =
        active.SetValue(null, 0)
        reached.Clear()
        let result: string = outcome path
        result, Seq.toArray reached

    let notices (piece: int) (path: string, expected: string) : bool =
        active.SetValue(null, piece)
        calls.SetValue(null, 0)
        let result: string = outcome path
        active.SetValue(null, 0)
        result <> expected

    let results: ResizeArray<string> = ResizeArray<string>()

    let measured: (bool * string * string * int array) array =
        cases
        |> Array.map (fun (line: string) ->
            let path: string = line.Substring 1
            let result, pieces = baseline path
            isNew line, path, result, pieces)

    let fresh, existing =
        measured |> Array.partition (fun (isNew: bool, _, _, _) -> isNew)

    for _, path, expected, pieces in fresh do
        let noticed: string =
            pieces
            |> Array.filter (fun (piece: int) -> notices piece (path, expected))
            |> Array.sort
            |> Array.map string
            |> String.concat ","

        let reachedPieces: string =
            pieces |> Array.sort |> Array.map string |> String.concat ","

        results.Add $"case\t%s{path}\t%s{noticed}\t%s{reachedPieces}"

    for piece in 1..pieceCount do
        // The first existing case that notices is enough.
        existing
        |> Array.tryFind (fun (_, path: string, expected: string, pieces: int array) ->
            Array.contains piece pieces && notices piece (path, expected))
        |> Option.iter (fun (_, path: string, _, _) -> results.Add $"existing\t%i{piece}\t%s{path}")

    File.WriteAllLines(output, results)
