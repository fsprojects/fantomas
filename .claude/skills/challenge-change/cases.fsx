// Tells what each new snapshot case proves about a change to Fantomas.Core.
//
//   dotnet fsi cases.fsx [base] [head]
//
// base defaults to where the branch left `main` of fsprojects/fantomas, by whatever name that remote
// has here, as far as it was last fetched. Without a head it takes the working tree,
// uncommitted and untracked files included. Both can be any commit the checkout has. The checkout
// needs a debug build of its own first: `dotnet build src/Fantomas.Core.SnapshotTests`.
//
// It splits the changed lines into pieces that can be switched off on their own: an operand of `+>`,
// a condition, a wrapper such as `indentPast`, the trivia before and after a `genNode`, a function
// called in place of another. All switches go into one build, in a copy under tmp/challenge-change/.
// Then it formats every new case with one piece off at a time. A case notices a piece when its result
// changes. Two cases that notice the same pieces most likely prove the same thing.
//
// Line coverage cannot tell this: `ifElse c a b` evaluates `a` and `b` whichever of them prints, so
// every case that reaches the line covers both.
#r "../../../artifacts/bin/Fantomas.FCS/debug/Fantomas.FCS.dll"

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open System.Threading.Tasks
open Microsoft.FSharp.Reflection
open Fantomas.FCS
open Fantomas.FCS.Syntax
open Fantomas.FCS.Text

let repo: string =
    Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "..", "..", ".."))

let casesFolder: string = "src/Fantomas.Core.SnapshotTests/cases/"

let start (workingDirectory: string) (file: string) (arguments: string list) : int * string =
    let info: ProcessStartInfo =
        ProcessStartInfo(file, arguments, WorkingDirectory = workingDirectory)

    info.RedirectStandardOutput <- true
    info.RedirectStandardError <- true
    use proc: Process = Process.Start info
    let stdout: Task<string> = proc.StandardOutput.ReadToEndAsync()
    let stderr: Task<string> = proc.StandardError.ReadToEndAsync()
    proc.WaitForExit()
    proc.ExitCode, stdout.Result + (if proc.ExitCode = 0 then "" else stderr.Result)

let run (workingDirectory: string) (file: string) (arguments: string list) : string =
    match start workingDirectory file arguments with
    | 0, output -> output
    | _, output ->
        eprintfn $"'%s{file} %s{String.Join(' ', arguments)}' failed:\n%s{output}"
        exit 1

let lines (text: string) : string array =
    text.Split('\n', StringSplitOptions.RemoveEmptyEntries)

let git (arguments: string list) : string =
    run repo "git" ("-c" :: "core.quotePath=false" :: arguments)

/// `origin` is the fork in a contributor's checkout, and its `main` can be old.
let upstreamMain: Lazy<string> =
    lazy
        (let remote: string =
            lines (git [ "remote"; "-v" ])
            |> Array.tryPick (fun (line: string) ->
                let m: Match =
                    Regex.Match(line, @"^(\S+)\s+\S*[:/]fsprojects/fantomas(\.git)?/?\s", RegexOptions.IgnoreCase)

                if m.Success then Some m.Groups[1].Value else None)
            |> Option.defaultValue "origin"

         $"%s{remote}/main")

let baseArgument, head =
    match fsi.CommandLineArgs[1..] with
    | [||] -> upstreamMain.Value, None
    | [| from |] -> from, None
    | [| from; head |] -> from, Some head
    | _ ->
        eprintfn "usage: dotnet fsi cases.fsx [base] [head]"
        exit 1

/// A folder per head, so that two runs do not touch each other's build.
let work: string =
    let name: string =
        match head with
        | None -> "working-tree"
        | Some head -> git([ "rev-parse"; "--verify"; $"%s{head}^{{commit}}" ]).Trim().Substring(0, 9)

    Path.Combine(repo, "tmp", "challenge-change", name)

let tree: string = Path.Combine(work, "tree")

let baseCommit: string =
    git([ "merge-base"; baseArgument; Option.defaultValue "HEAD" head ]).Trim()

let range: string list = baseCommit :: Option.toList head

let untracked (path: string) : string array =
    if head.IsSome then
        [||]
    else
        lines (git [ "ls-files"; "--others"; "--exclude-standard"; "--"; path ])

// ---- The cases

let isCase (path: string) : bool = Regex.IsMatch(path, @"/[^/.]+\.fsi?$")

let touchedCases: string array =
    let changed: string array =
        lines (
            git (
                [ "diff"; "--name-only"; "--no-renames"; "--diff-filter=AM" ]
                @ range
                @ [ "--"; casesFolder ]
            )
        )

    // A changed gold stands for its case.
    Array.append changed (untracked casesFolder)
    |> Array.map (fun (path: string) -> Regex.Replace(path, @"(\.[^./]+)?\.gold\.(fsi?)$", ".$2"))
    |> Array.filter isCase
    |> Array.distinct
    |> Array.sort

// ---- The tree to build

/// Bring the tree up to date and leave what did not change alone, so a second run builds little.
let copyInto (path: string) (content: byte array) : unit =
    let target: string = Path.Combine(tree, path)

    if not (File.Exists target) || File.ReadAllBytes target <> content then
        Directory.CreateDirectory(Path.GetDirectoryName target) |> ignore
        File.WriteAllBytes(target, content)

let fillTree () : unit =
    let source: string =
        match head with
        | None -> repo
        | Some head ->

            let unpacked: string = Path.Combine(work, "head")

            if Directory.Exists unpacked then
                Directory.Delete(unpacked, true)

            Directory.CreateDirectory unpacked |> ignore
            let archive: string = Path.Combine(work, "head.tar")
            git [ "archive"; "--format=tar"; "-o"; archive; head ] |> ignore
            run unpacked "tar" [ "-xf"; archive ] |> ignore
            File.Delete archive
            unpacked

    let files: string array =
        match head with
        | None -> lines (git [ "ls-files"; "--cached"; "--others"; "--exclude-standard" ])
        | Some head -> lines (git [ "ls-tree"; "-r"; "--name-only"; head ])

    // Git lists a file that was deleted without staging that.
    let wanted: HashSet<string> =
        files
        |> Array.filter (fun (path: string) -> File.Exists(Path.Combine(source, path)))
        |> HashSet<string>

    // A file that is gone would still be a case, or a golden one, in the tree.
    if Directory.Exists(Path.Combine(tree, "src")) then
        for path in Directory.GetFiles(Path.Combine(tree, "src"), "*", SearchOption.AllDirectories) do
            if not (wanted.Contains(Path.GetRelativePath(tree, path).Replace('\\', '/'))) then
                File.Delete path

    for path in files do
        let from: string = Path.Combine(source, path)

        if File.Exists from then
            copyInto path (File.ReadAllBytes from)

    let hash: string =
        Regex
            .Match(
                File.ReadAllText(Path.Combine(tree, "Directory.Build.props")),
                "<FCSCommitHash>([0-9a-f]+)</FCSCommitHash>"
            )
            .Groups[1].Value

    let deps: string = Path.Combine(repo, ".deps", hash)

    if not (Directory.Exists deps) then
        eprintfn $"%s{deps} is missing: build that commit once in the checkout."
        exit 1

    for path in Directory.GetFiles(deps, "*", SearchOption.AllDirectories) do
        copyInto (Path.GetRelativePath(repo, path)) (File.ReadAllBytes path)

// ---- The pieces

/// How a piece of the change can be switched off.
[<RequireQualifiedAccess>]
type Switch =
    /// Print nothing for this printer.
    | Drop
    /// Make a condition always true, or always false.
    | Force
    /// The same for a condition on the context.
    | ForceCtx
    | ForceTo of value: bool
    /// Leave out the trivia before the node, or after it.
    | Trivia of node: string
    /// Print what is inside, without the wrapper.
    | Unwrap
    /// Call what was called before the change.
    | Swap of before: string

/// An expression that is handed to a function of `Switches`.
type Wrap =
    {
        Range: range
        Switch: Switch
        Text: string
    }

    /// What goes in front of the expression, and `))` behind it.
    member this.Prefix(id: int) : string =
        match this.Switch with
        | Switch.Drop -> $"(Switches.drop %i{id} ("
        | Switch.Force -> $"(Switches.force %i{id} ("
        | Switch.ForceCtx -> $"(Switches.forceCtx %i{id} ("
        | Switch.ForceTo value -> $"(Switches.forceTo %b{value} %i{id} ("
        | Switch.Trivia node -> $"(Switches.trivia %i{id} (enterNode (%s{node})) (leaveNode (%s{node})) ("
        | Switch.Unwrap -> $"(Switches.unwrap %i{id} ("
        | Switch.Swap before -> $"(Switches.swap %i{id} (%s{before}) ("

    /// One description per number the switch takes.
    member this.Pieces: string list =
        let text: string = this.Text

        match this.Switch with
        | Switch.Drop -> [ $"without `%s{text}`" ]
        | Switch.Force
        | Switch.ForceCtx -> [ $"`%s{text}` always true"; $"`%s{text}` always false" ]
        | Switch.ForceTo value -> [ $"`%s{text}` always %b{value}" ]
        | Switch.Trivia _ ->
            [
                $"`%s{text}` without the trivia before it"
                $"`%s{text}` without the trivia after it"
            ]
        | Switch.Unwrap -> [ $"without the `%s{text}` around it" ]
        | Switch.Swap before -> [ $"`%s{before}` again instead of `%s{text}`" ]

/// The names in `Context.fsi` that take a printer as their last argument and give one back, with
/// the number of arguments before it.
let wrappers: Lazy<Map<string, int>> =
    lazy
        (let topLevelArrows (signature: string) : string list =
            let parts: ResizeArray<string> = ResizeArray<string>()
            let mutable depth: int = 0
            let mutable from: int = 0

            for i in 0 .. signature.Length - 1 do
                match signature[i] with
                | '(' -> depth <- depth + 1
                | ')' -> depth <- depth - 1
                | '-' when depth = 0 && i + 1 < signature.Length && signature[i + 1] = '>' ->
                    parts.Add(signature.Substring(from, i - from).Trim())
                    from <- i + 2
                | _ -> ()

            parts.Add(signature.Substring(from).Trim())
            List.ofSeq parts

         let isPrinter (part: string) : bool =
             part.EndsWith("(Context -> Context)", StringComparison.Ordinal)

         File.ReadAllLines(Path.Combine(tree, "src", "Fantomas.Core", "Context.fsi"))
         |> Array.choose (fun (line: string) ->
             let m: Match = Regex.Match(line, @"^val (\w+): (.*)$")

             if not m.Success then
                 None
             else

                 match List.rev (topLevelArrows m.Groups[2].Value) with
                 | "Context" :: "ctx: Context" :: last :: before when isPrinter last ->
                     Some(m.Groups[1].Value, before.Length)
                 | result :: last :: before when isPrinter result && isPrinter last ->
                     Some(m.Groups[1].Value, before.Length)
                 | _ -> None)
         |> Array.filter (fun (name: string, _) ->
             not (name.StartsWith("ifElse", StringComparison.Ordinal))
             && not (name.StartsWith("onlyIf", StringComparison.Ordinal)))
         |> Map.ofArray)

let nameOf (e: SynExpr) : string =
    match e with
    | SynExpr.Ident ident -> ident.idText
    | SynExpr.LongIdent(longDotId = SynLongIdent(id = [ ident ])) -> ident.idText
    | _ -> ""

/// The function an application calls, and the arguments it has so far.
let rec callOf (e: SynExpr) : string * SynExpr list =
    match e with
    | SynExpr.App(isInfix = false; funcExpr = f; argExpr = argument) ->
        let name, arguments = callOf f
        name, arguments @ [ argument ]
    | _ -> nameOf e, []

[<return: Struct>]
let (|Infix|_|) (e: SynExpr) : struct (string * SynExpr * SynExpr) voption =
    match e with
    | SynExpr.App(funcExpr = SynExpr.App(isInfix = true; funcExpr = operator; argExpr = left); argExpr = right) ->
        ValueSome(struct (nameOf operator, left, right))
    | _ -> ValueNone

let pieces
    (source: string array)
    (isChanged: range -> bool)
    (nameBefore: range -> string option)
    (parsed: ParsedInput)
    : Wrap list =
    let found: ResizeArray<Wrap> = ResizeArray<Wrap>()

    let textOf (range: range) : string =
        let first: string = source[range.StartLine - 1]

        if range.StartLine = range.EndLine then
            first.Substring(range.StartColumn, range.EndColumn - range.StartColumn)
        else
            first.Substring(range.StartColumn).Trim() + " ..."

    let add (switch: Switch) (e: SynExpr) : unit =
        if isChanged e.Range then
            found.Add
                {
                    Range = e.Range
                    Switch = switch
                    Text = textOf e.Range
                }

    let drop (e: SynExpr) : unit =
        match e with
        | Infix(struct ("op_PlusGreater", _, _)) -> ()
        | _ -> add Switch.Drop e

    let forceTo (value: bool) (e: SynExpr) : unit = add (Switch.ForceTo value) e

    let visit (e: SynExpr) : unit =
        match e with
        | Infix(struct ("op_PlusGreater", left, right)) ->
            drop left
            drop right
        | Infix(struct ("op_BooleanAnd", left, right)) ->
            forceTo true left
            forceTo true right
        | Infix(struct ("op_BooleanOr", left, right)) ->
            forceTo false left
            forceTo false right
        | SynExpr.IfThenElse(ifExpr = condition) -> add Switch.Force condition
        | SynExpr.App(isInfix = false; argExpr = argument) ->
            match argument with
            | SynExpr.Const(constant = SynConst.Bool value) -> forceTo (not value) argument
            | _ -> ()

            match callOf e with
            | ("ifElse" | "onlyIf" | "onlyIfNot"), [ condition ] -> add Switch.Force condition
            | ("ifElseCtx" | "onlyIfCtx"), [ condition ] -> add Switch.ForceCtx condition
            | "genNode", [ node ] -> add (Switch.Trivia(textOf node.Range)) e
            | name, arguments when Map.tryFind name wrappers.Value = Some arguments.Length -> add Switch.Unwrap e
            | _ -> ()

            // A wrapper without arguments before the printer is an identifier, not an application.
            match e with
            | SynExpr.App(funcExpr = f) when Map.tryFind (nameOf f) wrappers.Value = Some 0 -> add Switch.Unwrap f
            | _ -> ()
        | _ when nameOf e <> "" -> nameBefore e.Range |> Option.iter (fun (old: string) -> add (Switch.Swap old) e)
        | _ -> ()

    // The tree has no visitor here, and only expressions matter: walk every union, tuple and list.
    let rec walk (value: obj) : unit =
        match value with
        | null
        | :? string
        | :? range -> ()
        | :? System.Collections.IEnumerable as many ->
            for each in many do
                walk each
        | _ ->

            match value with
            | :? SynExpr as e -> visit e
            | :? SynMatchClause as clause ->
                let (SynMatchClause(whenExpr = guard)) = clause
                Option.iter (add Switch.Force) guard
            | _ -> ()

            let kind: Type = value.GetType()

            if FSharpType.IsUnion(kind, true) then
                for each in snd (FSharpValue.GetUnionFields(value, kind, true)) do
                    walk each
            elif FSharpType.IsTuple kind then
                for each in FSharpValue.GetTupleFields value do
                    walk each
            elif FSharpType.IsRecord(kind, true) && kind.Namespace = "Fantomas.FCS.Syntax" then
                for each in FSharpValue.GetRecordFields(value, true) do
                    walk each

    walk parsed

    found
    |> Seq.distinctBy (fun (wrap: Wrap) ->
        wrap.Switch, wrap.Range.StartLine, wrap.Range.StartColumn, wrap.Range.EndLine, wrap.Range.EndColumn)
    |> List.ofSeq

/// Put every wrap in the text. The lines after the first of a wrapped expression move right by what
/// its prefix takes, so they keep their place under it.
let insert (source: string array) (wraps: (int * Wrap) list) : string array =
    source
    |> Array.mapi (fun (index: int) (text: string) ->
        let line: int = index + 1

        let shift: int =
            wraps
            |> List.sumBy (fun (id: int, wrap: Wrap) ->
                if wrap.Range.StartLine < line && line <= wrap.Range.EndLine then
                    (wrap.Prefix id).Length
                else
                    0)

        let size (wrap: Wrap) : int * int =
            wrap.Range.EndLine - wrap.Range.StartLine, wrap.Range.EndColumn - wrap.Range.StartColumn

        // At one column the closing ones come first, the inner before the outer; then the opening
        // ones, the outer before the inner.
        let closing: ((int * int * (int * int)) * string) list =
            wraps
            |> List.choose (fun (_, wrap: Wrap) ->
                if wrap.Range.EndLine = line then
                    Some((wrap.Range.EndColumn, 0, size wrap), "))")
                else
                    None)

        let opening: ((int * int * (int * int)) * string) list =
            wraps
            |> List.choose (fun (id: int, wrap: Wrap) ->
                if wrap.Range.StartLine = line then
                    let height, width = size wrap
                    Some((wrap.Range.StartColumn, 1, (-height, -width)), wrap.Prefix id)
                else
                    None)

        let result: Text.StringBuilder = Text.StringBuilder()
        let mutable at: int = 0

        for (column: int, _, _), inserted in List.sortBy fst (closing @ opening) do
            result.Append(text, at, column - at).Append(inserted) |> ignore
            at <- column

        result.Append(text, at, text.Length - at) |> ignore

        if String.IsNullOrWhiteSpace text then
            text
        else
            String(' ', shift) + result.ToString())

let switchesSource: string =
    """/// Generated by challenge-change: one piece of the change can be switched off at a time.
module Switches

let mutable off: int = 0
let reached: System.Collections.Generic.HashSet<int> = System.Collections.Generic.HashSet<int>()

/// Since the last reset.
let mutable calls: int = 0

/// A piece can be what ends a loop or a recursion. Without it that has to end in an exception, which
/// a stack overflow is not.
let reach (id: int) : unit =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    calls <- calls + 1
    if off <> 0 && calls > 1_000_000 then failwith "This piece ends a loop."
    lock reached (fun () -> reached.Add id |> ignore)

let drop (id: int) (f: 'a -> 'a) : 'a -> 'a =
    fun x ->
        reach id
        if off = id then x else f x

let force (id: int) (value: bool) : bool =
    reach id
    reach (id + 1)
    if off = id then true
    elif off = id + 1 then false
    else value

let forceTo (forced: bool) (id: int) (value: bool) : bool =
    reach id
    if off = id then forced else value

let forceCtx (id: int) (f: 'a -> bool) : 'a -> bool = fun x -> force id (f x)

let trivia (id: int) (enter: 'a -> 'a) (leave: 'a -> 'a) (whole: ('a -> 'a) -> 'a -> 'a) : ('a -> 'a) -> 'a -> 'a =
    fun f x ->
        reach id
        reach (id + 1)
        if off = id then leave (f x)
        elif off = id + 1 then f (enter x)
        else whole f x

let swap (id: int) (before: 'a -> 'b) (now: 'a -> 'b) : 'a -> 'b =
    fun x ->
        reach id
        if off = id then before x else now x

let unwrap (id: int) (wrapper: ('a -> 'a) -> 'a -> 'a) : ('a -> 'a) -> 'a -> 'a =
    fun f x ->
        reach id
        if off = id then f x else wrapper f x
"""

type Piece =
    {
        Id: int
        File: string
        Line: int
        Text: string
    }

/// The names in some lines, with the line and the column of each, and everything else that is no
/// white space or explanatory comment.
let tokens (from: int) (text: string seq) : (string * int * int) array =
    text
    |> Seq.mapi (fun (index: int) (line: string) ->
        Regex.Matches(line, @"//.*$|\w+|[^\w\s]")
        |> Seq.filter (fun (m: Match) -> not (m.Value.StartsWith("//", StringComparison.Ordinal)))
        |> Seq.map (fun (m: Match) -> m.Value, from + index, m.Index))
    |> Seq.concat
    |> Array.ofSeq

/// The name each name in a changed place took over from, by its place, when names are all
/// that differs, however the lines around it moved. This only compares text: a name can sit in a
/// string or a pattern too, so `pieces` looks for the expression at that place.
let replacements (from: int) (removed: string seq) (added: string seq) : (pos * string) list =
    let before, after = tokens 0 removed, tokens from added

    if before.Length <> after.Length then
        []
    else

        let isName (text: string) : bool = Regex.IsMatch(text, @"^[a-z]\w*$")

        let differing: ((string * int * int) * (string * int * int)) array =
            Array.zip before after
            |> Array.filter (fun ((old, _, _), (now, _, _)) -> old <> now)

        if
            not (
                differing
                |> Array.forall (fun ((old, _, _), (now, _, _)) -> isName old && isName now)
            )
        then
            []
        else

            [
                for (old, _, _), (_, line, column) in differing do
                    Position.mkPos line column, old
            ]

/// Changed lines per file, as the head has them, and what replaced something else in them.
let changedLines, replaced =
    let swaps: Dictionary<string * pos, string> = Dictionary<string * pos, string>()

    let removed, added = ResizeArray<string>(), ResizeArray<string>()
    let mutable hunkStart: int = 0
    let perFile: Dictionary<string, HashSet<int>> = Dictionary<string, HashSet<int>>()
    let mutable current: string = ""

    let endHunk () : unit =
        if removed.Count > 0 && added.Count > 0 then
            for place, old in replacements hunkStart removed added do
                swaps[(current, place)] <- old

        removed.Clear()
        added.Clear()

    for line in
        lines (
            git (
                [
                    "diff"
                    "-U0"
                    "--no-renames"
                    "--no-ext-diff"
                    "--src-prefix=a/"
                    "--dst-prefix=b/"
                ]
                @ range
                @ [ "--"; "src/Fantomas.Core/*.fs" ]
            )
        ) do
        if line.StartsWith("+++ b/", StringComparison.Ordinal) then
            current <- line.Substring(6).TrimEnd('\t')
            perFile[current] <- HashSet<int>()
        elif
            line.StartsWith("diff --git", StringComparison.Ordinal)
            || line.StartsWith("--- a/", StringComparison.Ordinal)
        then
            endHunk ()
        elif line.StartsWith("-", StringComparison.Ordinal) then
            removed.Add(line.Substring 1)
        elif line.StartsWith("+", StringComparison.Ordinal) then
            added.Add(line.Substring 1)
        else

            let m: Match = Regex.Match(line, @"^@@ -\S+ \+(\d+)(?:,(\d+))? @@")

            if m.Success then
                endHunk ()
                let first: int = int m.Groups[1].Value
                hunkStart <- first
                let count: int = if m.Groups[2].Success then int m.Groups[2].Value else 1

                for each in first .. first + count - 1 do
                    perFile[current].Add each |> ignore

    endHunk ()

    for path in untracked "src/Fantomas.Core/*.fs" do
        perFile[path] <- HashSet<int>(seq { 1 .. File.ReadAllLines(Path.Combine(repo, path)).Length })

    [ for entry in perFile -> entry.Key, entry.Value ], swaps

let build () : int * string =
    start
        tree
        "dotnet"
        [
            "build"
            "src/Fantomas.Core.SnapshotTests"
            "-p:EnableSourceControlManagerQueries=false"
            "-p:TreatWarningsAsErrors=false"
            "-p:WarningsAsErrors="
        ]

/// Build the tree with a switch around every piece, and leave out the pieces that do not compile.
let buildPieces () : Piece list * int =
    let project: string =
        Path.Combine(tree, "src", "Fantomas.Core", "Fantomas.Core.fsproj")

    let projectText: string = File.ReadAllText project
    let firstFile: string = "<Compile Include=\"AssemblyInfo.fs\" />"

    if not (projectText.Contains firstFile) then
        failwith "Fantomas.Core.fsproj no longer starts with AssemblyInfo.fs: change where cases.fsx adds Switches.fs."

    File.WriteAllText(project, projectText.Replace(firstFile, firstFile + "<Compile Include=\"Switches.fs\" />"))
    File.WriteAllText(Path.Combine(tree, "src", "Fantomas.Core", "Switches.fs"), switchesSource)

    let sources: Map<string, string array> =
        changedLines
        |> List.map (fun (path: string, _) -> path, File.ReadAllLines(Path.Combine(tree, path)))
        |> Map.ofList

    let numbered: (int * (string * Wrap)) list =
        let all: (string * Wrap) list =
            changedLines
            |> List.collect (fun (path: string, changed: HashSet<int>) ->
                let text: string = String.Join('\n', sources[path])
                let parsed, _ = Parse.parseFile false (SourceText.ofString text) []

                let isChanged (range: range) : bool =
                    Seq.forall changed.Contains (seq { range.StartLine .. range.EndLine })

                let nameBefore (range: range) : string option =
                    match replaced.TryGetValue((path, range.Start)) with
                    | true, old -> Some old
                    | _ -> None

                pieces sources[path] isChanged nameBefore parsed
                |> List.map (fun (wrap: Wrap) -> path, wrap))

        let ids: int list =
            all |> List.scan (fun (id: int) (_, wrap: Wrap) -> id + wrap.Pieces.Length) 1

        List.zip (List.take all.Length ids) all

    let rec attempt (left: int) (wraps: (int * (string * Wrap)) list) : (int * (string * Wrap)) list =
        for KeyValue(path, source) in sources do
            let here: (int * Wrap) list =
                wraps
                |> List.choose (fun (id: int, (file: string, wrap: Wrap)) ->
                    if file = path then Some(id, wrap) else None)

            File.WriteAllLines(Path.Combine(tree, path), insert source here)

        match build () with
        | 0, _ -> wraps
        | _, output ->

            let failing: Set<string * int> =
                Regex.Matches(output, @"src[/\\]Fantomas\.Core[/\\](\w+\.fs)\((\d+),\d+\): error")
                |> Seq.map (fun (m: Match) -> $"src/Fantomas.Core/%s{m.Groups[1].Value}", int m.Groups[2].Value)
                |> Set.ofSeq

            let kept: (int * (string * Wrap)) list =
                wraps
                |> List.filter (fun (_, (path: string, wrap: Wrap)) ->
                    not (
                        Set.exists
                            (fun (file: string, line: int) ->
                                file = path && wrap.Range.StartLine <= line && line <= wrap.Range.EndLine)
                            failing
                    ))

            if left = 0 || kept.Length = wraps.Length then
                let errors: string =
                    lines output
                    |> Array.filter (fun line -> line.Contains ": error")
                    |> Array.truncate 10
                    |> String.concat "\n"

                eprintfn $"The tree does not build:\n%s{errors}"
                exit 1
            else
                attempt (left - 1) kept

    let kept: (int * (string * Wrap)) list = attempt 5 numbered

    let result: Piece list =
        kept
        |> List.collect (fun (id: int, (path: string, wrap: Wrap)) ->
            wrap.Pieces
            |> List.mapi (fun (index: int) (text: string) ->
                {
                    Id = id + index
                    File = Path.GetFileName path
                    Line = wrap.Range.StartLine
                    Text = text
                }))

    result, numbered.Length - kept.Length

// ---- Measure

if touchedCases.Length = 0 then
    printfn $"No snapshot case was added or changed since %s{baseCommit.Substring(0, 9)} (%s{baseArgument})."
    exit 0

if changedLines.IsEmpty then
    printfn
        $"Nothing changed in src/Fantomas.Core/*.fs since %s{baseCommit.Substring(0, 9)} (%s{baseArgument}), so there is nothing for a case to prove."

    exit 0

Directory.CreateDirectory work |> ignore

let runIn (root: string) (arguments: string list) : unit =
    let script: string = Path.Combine(root, "challenge-change-run.fsx")
    File.Copy(Path.Combine(__SOURCE_DIRECTORY__, "run.fsx"), script, true)
    run root "dotnet" ("fsi" :: script :: arguments) |> ignore

let baseTree: Task<string> =
    Task.Run(fun () ->
        run
            repo
            "dotnet"
            [
                "fsi"
                Path.Combine(repo, ".claude", "skills", "pr-description", "build.fsx")
                baseCommit
            ]
        |> lines
        |> Array.last
        |> fun (path: string) -> path.Trim())

fillTree ()
let allPieces, uncompiled = buildPieces ()

/// Git writes `/` on every platform, and `Directory.GetFiles` does not.
let inTree (path: string) : string =
    Path.GetFullPath(Path.Combine(tree, path))

/// The new cases as they are in the tree, for both builds: the base has none of them.
let freshList: string = Path.Combine(work, "fresh.txt")
File.WriteAllLines(freshList, Array.map inTree touchedCases)

let onBase, onHead = Path.Combine(work, "base.txt"), Path.Combine(work, "head.txt")
let onPieces: string = Path.Combine(work, "pieces.txt")

let allList: string =
    let path: string = Path.Combine(work, "all.txt")
    let touched: HashSet<string> = HashSet<string>(Array.map inTree touchedCases)

    let existing: string array =
        Directory.GetFiles(inTree casesFolder, "*", SearchOption.AllDirectories)
        |> Array.filter (fun (path: string) -> isCase (path.Replace('\\', '/')) && not (touched.Contains path))
        |> Array.sort
        |> Array.map (fun (path: string) -> "-" + path)

    File.WriteAllLines(path, Array.append (Array.map (fun path -> "+" + inTree path) touchedCases) existing)
    path

let lastId: int =
    allPieces |> List.fold (fun (last: int) piece -> max last piece.Id) 0

Task.WaitAll(
    Task.Run(fun () -> runIn baseTree.Result [ freshList; onBase ]),
    Task.Run(fun () ->
        runIn tree [ freshList; onHead ]
        runIn tree [ allList; onPieces; string lastId ])
)

// ---- Report

let sameAsBase: Set<string> =
    Array.zip3 touchedCases (File.ReadAllLines onBase) (File.ReadAllLines onHead)
    |> Array.choose (fun (path: string, before: string, after: string) -> if before = after then Some path else None)
    |> Set.ofArray

let ids (text: string) : Set<int> =
    text.Split(',', StringSplitOptions.RemoveEmptyEntries)
    |> Seq.map int
    |> Set.ofSeq

let results: string array array =
    File.ReadAllLines onPieces |> Array.map (fun line -> line.Split '\t')

let noticedByExisting: Set<int> =
    results
    |> Seq.choose (fun parts -> if parts[0] = "existing" then Some(int parts[1]) else None)
    |> Set.ofSeq

let noticed: (string * Set<int>) list =
    [
        for parts in results do
            if parts[0] = "case" then
                Path.GetRelativePath(tree, parts[1]).Replace('\\', '/'), ids parts[2]
    ]

let short (path: string) : string = path.Substring casesFolder.Length

let describe (id: int) : string =
    let piece: Piece = allPieces |> List.find (fun each -> each.Id = id)
    $"  #%i{id} %s{piece.File}:%i{piece.Line} %s{piece.Text}"

let numbers (ids: Set<int>) : string =
    ids |> Seq.map (fun id -> $"#%i{id}") |> String.concat " "

let noticedByNew: Set<int> = noticed |> Seq.map snd |> Set.unionMany
let title (text: string) : unit = printfn $"\n%s{text}\n"

printfn
    $"%i{touchedCases.Length} cases added or changed since %s{baseCommit.Substring(0, 9)}, %i{allPieces.Length} pieces of the change to switch off."

if uncompiled > 0 then
    printfn $"%i{uncompiled} places could not get a switch, and are not measured."

let onlyExisting: int = (noticedByExisting - noticedByNew).Count

if onlyExisting > 0 then
    printfn $"Pieces that only existing cases notice, not listed: %i{onlyExisting}."

if not noticedByNew.IsEmpty then
    if noticedByNew.IsSubsetOf noticedByExisting then
        title "PIECES THE NEW CASES NOTICE (existing cases notice all of them too)"
    else
        title "PIECES THE NEW CASES NOTICE (* no existing case does)"

for id in noticedByNew do
    printfn $"""%s{if noticedByExisting.Contains id then " " else "*"}%s{describe id}"""

let proving, same =
    noticed
    |> List.partition (fun (path: string, _) -> not (sameAsBase.Contains path))

let unmeasured, grouped =
    proving |> List.partition (fun (_, ids: Set<int>) -> ids.IsEmpty)

if not grouped.IsEmpty then
    title "CASES THAT NEED THE CHANGE, GROUPED BY WHAT THEY NOTICE (two in one group: likely one too many)"

for ids, group in grouped |> List.groupBy snd do
    let more: bool =
        grouped
        |> List.exists (fun (_, other: Set<int>) -> Set.isProperSubset ids other)

    printfn
        $"""  %s{numbers ids}%s{if more then
                                    "   (another case notices all of this, and more)"
                                else
                                    ""}"""

    for path, _ in group do
        printfn $"    %s{short path}"

if not unmeasured.IsEmpty then
    title "CASES THAT NEED THE CHANGE, BUT NOTICE NO PIECE (not compared: undo parts by hand)"

    for path, _ in unmeasured do
        printfn $"    %s{short path}"

if not same.IsEmpty then
    title "CASES WITH THE SAME RESULT WITHOUT THE CHANGE (at most a guard: say what for)"

    for path, ids in same do
        printfn
            $"""    %s{short path}   %s{if ids.IsEmpty then
                                            "notices nothing"
                                        else
                                            "notices " + numbers ids}"""

let unnoticed: Piece list =
    allPieces
    |> List.filter (fun piece ->
        not (noticedByNew.Contains piece.Id)
        && not (noticedByExisting.Contains piece.Id))

if not unnoticed.IsEmpty then
    title "PIECES NO CASE NOTICES (not needed, missing a case, or an argument that has to be there)"
    unnoticed |> List.iter (fun piece -> printfn $"%s{describe piece.Id}")
