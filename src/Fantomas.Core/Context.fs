module internal Fantomas.Core.Context

open System
open Fantomas.FCS.Text
open Fantomas.Core
open Fantomas.Core.SyntaxOak

[<return: Struct>]
let (|CommentOrDefineEvent|_|) (we: WriterEvent) : WriterEvent voption =
    match we with
    | WriteTrivia _ -> ValueSome we
    | _ -> ValueNone

[<return: Struct>]
let (|EmptyWrite|_|) (we: WriterEvent) : unit voption =
    match we with
    | Write v
    | WriteTrivia v ->
        if String.IsNullOrWhiteSpace v then
            ValueSome()
        else
            ValueNone
    | _ -> ValueNone

type Size =
    | CharacterWidth of maxWidth: Num
    | NumberOfItems of items: Num * maxItems: Num

[<Struct>]
type WriteModelMode =
    | Standard
    | Dummy
    | ShortExpression of lastColumn: int
    | ConfirmedMultiline

type WriterModel =
    {
        LineCount: int
        Indent: int
        AtColumn: int
        WriteBeforeNewline: string
        Mode: WriteModelMode
        Column: int
    }

    member x.IsDummy: bool =
        match x.Mode with
        | Dummy -> true
        | _ -> false

module WriterModel =
    /// A function rather than a value: a module-level value is a static field, and a thread
    /// reading it while the module is still initializing sees null. Every context starts from
    /// a fresh record anyway, so there is nothing to share.
    let init () : WriterModel =
        {
            LineCount = 0
            Indent = 0
            AtColumn = 0
            WriteBeforeNewline = ""
            Mode = Standard
            Column = 0
        }

    /// Process a single WriterEvent and return the updated WriterModel.
    /// This only tracks where the text ends up (line count, column, indent) and the mode, no text is built here.
    /// That happens later in `dump`, by walking the EventList.
    let update (maxPageWidth: int) (event: WriterEvent) (m: WriterModel) : WriterModel =
        let startNewLine () : WriterModel =
            let indent: int = max m.Indent m.AtColumn

            { m with
                LineCount = m.LineCount + 1
                Indent = indent
                Column = indent
                WriteBeforeNewline = ""
            }

        let apply () : WriterModel =
            match event with
            | WriteLine
            | WriteLineBecauseOfTrivia -> startNewLine ()
            | WriteLineInsideStringConst
            | WriteLineInsideTrivia ->
                { m with
                    LineCount = m.LineCount + 1
                    Column = 0
                }
            | Write s
            | WriteTrivia s ->
                { m with
                    Column = m.Column + String.visualWidth s
                }
            | WriteBeforeNewline s -> { m with WriteBeforeNewline = s }
            | IndentBy x ->
                { m with
                    Indent =
                        if m.AtColumn >= m.Indent + x then
                            m.AtColumn + x
                        else
                            m.Indent + x
                }
            | UnIndentBy x ->
                { m with
                    Indent = max m.AtColumn (m.Indent - x)
                }
            | SetAtColumn c
            | RestoreAtColumn c -> { m with AtColumn = c }
            | SetIndent c
            | RestoreIndent c -> { m with Indent = c }
            | NodeStart _
            | NodeEnd _
            | Start
            | Placeholder -> m

        match m.Mode with
        | Dummy
        | Standard -> apply ()
        | ConfirmedMultiline -> m
        | ShortExpression lastColumn ->
            let needsNewLine: bool =
                match event with
                | WriteLine
                | WriteLineBecauseOfTrivia
                | WriteLineInsideStringConst -> true
                // A trivia line comment after code waits for the end of the line, so nothing can follow it there:
                //     first // comment
                //     second
                | Write _
                | WriteTrivia _ -> String.isNotNullOrEmpty m.WriteBeforeNewline
                | _ -> false

            // The column is that of before this event. Text that goes past the limit is still counted, and the event
            // after it ends the attempt. When no event follows, `shortExpressionWithFallback` finds out by the column.
            let isTooLong: bool = m.Column > min lastColumn maxPageWidth

            if needsNewLine || isTooLong then
                { m with Mode = ConfirmedMultiline }
            else
                apply ()

module WriterEvents =
    /// Splits text over several lines, a string or a trivia block comment, into an event for each line and each newline.
    let normalize (event: WriterEvent) : WriterEvent list =
        match event with
        | Write text
        | WriteTrivia text when text.Contains("\n") ->
            // What is trivia stays trivia.
            let writeText, writeLine =
                match event with
                | WriteTrivia _ -> WriteTrivia, WriteLineInsideTrivia
                | _ -> Write, WriteLineInsideStringConst

            // Trustworthy multiline string in the original AST can contain \r
            // Internally we process everything with \n and at the end we respect the .editorconfig end_of_line setting.
            let lines: string array = text.Replace("\r", "").Split('\n')

            [
                for index, line in Seq.indexed lines do
                    if index > 0 then
                        writeLine

                    writeText line
            ]
        | _ -> [ event ]

[<System.Diagnostics.DebuggerDisplay("\"{Dump()}\""); NoComparison>]
type Context =
    {
        Config: FormatConfig
        WriterModel: WriterModel
        WriterEvents: EventList
        FormattedCursor: pos option
        DebugMode: bool
    }

    static member Default =
        {
            Config = FormatConfig.Default
            WriterModel = WriterModel.init ()
            WriterEvents = EventList()
            FormattedCursor = None
            DebugMode = false
        }

    static member Create config : Context =
        { Context.Default with Config = config }

    member x.WithDummy(f: Context -> Context) =
        let backupPoint = x.WriterEvents.CreateBackupPoint()

        let dummyCtx =
            { x with
                WriterModel =
                    { x.WriterModel with
                        Mode = Dummy
                        WriteBeforeNewline = ""
                    }
            }

        let result = f dummyCtx
        x.WriterEvents.RollbackTo(backupPoint)
        result

    member x.Column = x.WriterModel.Column

let writerEvent (e: WriterEvent) (ctx: Context) : Context =
    // One event could contain a multiline string or code comments.
    // These need to be split up in multiple events.
    // Splitting is rare, so keep the common case off the list-building path entirely.
    let isSingleEvent =
        match e with
        | Write s
        // IndexOf(char) is the ordinal single-character search; string.Contains(char) is not available on netstandard2.0.
        | WriteTrivia s -> isNull s || s.IndexOf('\n') < 0
        | _ -> true

    if isSingleEvent then
        ctx.WriterEvents.Append(e) |> ignore

        { ctx with
            WriterModel = WriterModel.update ctx.Config.MaxLineLength e ctx.WriterModel
        }
    else
        let evs = WriterEvents.normalize e

        for ev in evs do
            ctx.WriterEvents.Append(ev) |> ignore

        { ctx with
            WriterModel =
                (ctx.WriterModel, evs)
                ||> List.fold (fun m e -> WriterModel.update ctx.Config.MaxLineLength e m)
        }

let hasWriteBeforeNewlineContent ctx =
    String.isNotNullOrEmpty ctx.WriterModel.WriteBeforeNewline

let finalizeWriterModel (ctx: Context) =
    if hasWriteBeforeNewlineContent ctx then
        writerEvent (Write ctx.WriterModel.WriteBeforeNewline) ctx
    else
        ctx

let dump (isSelection: bool) (ctx: Context) =
    let ctx = finalizeWriterModel ctx
    let newline = ctx.Config.EndOfLine.NewLineString
    let sb = System.Text.StringBuilder()
    let mutable indent = 0
    let mutable atColumn = 0
    let mutable writeBeforeNewline = ""

    let doNewline () =
        indent <- max indent atColumn

        if writeBeforeNewline.Length > 0 then
            sb.Append(writeBeforeNewline) |> ignore
            writeBeforeNewline <- ""

        // Trim trailing spaces on the current line
        while sb.Length > 0 && sb.[sb.Length - 1] = ' ' do
            sb.Remove(sb.Length - 1, 1) |> ignore

        sb.Append(newline) |> ignore
        sb.Append(String.replicate indent " ") |> ignore

    for ev in ctx.WriterEvents.ToSeq() do
        match ev with
        | Write s
        | WriteTrivia s -> sb.Append(s) |> ignore
        | WriteLine
        | WriteLineBecauseOfTrivia -> doNewline ()
        | WriteLineInsideStringConst -> sb.Append(newline) |> ignore
        | WriteLineInsideTrivia -> sb.Append(newline) |> ignore
        | WriteBeforeNewline s -> writeBeforeNewline <- s
        | IndentBy x -> indent <- if atColumn >= indent + x then atColumn + x else indent + x
        | UnIndentBy x -> indent <- max atColumn (indent - x)
        | SetAtColumn c -> atColumn <- c
        | RestoreAtColumn c -> atColumn <- c
        | SetIndent c -> indent <- c
        | RestoreIndent c -> indent <- c
        | NodeStart _
        | NodeEnd _
        | Start
        | Placeholder -> ()

    // Trim trailing spaces on the last line
    while sb.Length > 0 && sb.[sb.Length - 1] = ' ' do
        sb.Remove(sb.Length - 1, 1) |> ignore

    let code = sb.ToString()

    let code = if isSelection then code else code.TrimStart('\r', '\n')

    {
        Code = code
        Cursor = ctx.FormattedCursor
        Issues = []
    }

let dumpEvents (ctx: Context) : WriterEvent array = ctx.WriterEvents.ToSeq() |> Seq.toArray

type Context with

    member x.FinalizeModel = finalizeWriterModel x

    member x.Dump() = (dump false x).Code

/// Walk backward to the first non-empty write on the current line, stopping at the line start.
let lastWriteEventOnLastLine ctx =
    let mutable current = ctx.WriterEvents.Tail
    let mutable result = None

    while not (isNull current) do
        match current.Event with
        | WriteLine
        | WriteLineBecauseOfTrivia
        | WriteLineInsideStringConst -> current <- null
        | Write w
        | WriteTrivia w when (String.length w > 0) ->
            result <- Some w
            current <- null
        | _ -> current <- current.Prev

    result

let lastWriteEventIsNewline ctx =
    let mutable current = ctx.WriterEvents.Tail
    let mutable result = false

    while not (isNull current) do
        match current.Event with
        | RestoreIndent _
        | RestoreAtColumn _
        | UnIndentBy _
        | EmptyWrite -> current <- current.Prev
        | WriteLineBecauseOfTrivia
        | WriteLine ->
            result <- true
            current <- null
        | _ -> current <- null

    result

/// Check if the DLL tail has a complete blank line (two or more newline events)
/// before any content. Walks backward, skipping indent/restore events.
let hasBlankLineBeforeLastWrite ctx =
    let mutable current = ctx.WriterEvents.Tail
    let mutable newlineCount = 0

    while not (isNull current) do
        match current.Event with
        | WriteLine
        | WriteLineBecauseOfTrivia ->
            newlineCount <- newlineCount + 1
            current <- current.Prev
        | EmptyWrite
        | IndentBy _
        | UnIndentBy _
        | SetIndent _
        | RestoreIndent _
        | SetAtColumn _
        | RestoreAtColumn _ -> current <- current.Prev
        | _ -> current <- null

    newlineCount > 1

// A few utility functions from https://github.com/fsharp/powerpack/blob/master/src/FSharp.Compiler.CodeDom/generator.fs

let indent (ctx: Context) =
    // if atColumn is bigger then after indent, then we use atColumn as base for indent
    writerEvent (IndentBy ctx.Config.IndentSize) ctx

let unindent (ctx: Context) =
    writerEvent (UnIndentBy ctx.Config.IndentSize) ctx

let atIndentLevel alsoSetIndent level (f: Context -> Context) (ctx: Context) =
    if level < 0 then
        invalidArg "level" "The indent level cannot be negative."

    let m = ctx.WriterModel
    let oldIndent = m.Indent
    let oldColumn = m.AtColumn

    (writerEvent (SetAtColumn level)
     >> if alsoSetIndent then writerEvent (SetIndent level) else id
     >> f
     >> writerEvent (RestoreAtColumn oldColumn)
     >> writerEvent (RestoreIndent oldIndent))
        ctx

let atCurrentColumn (f: _ -> Context) (ctx: Context) = atIndentLevel false ctx.Column f ctx

let atCurrentColumnIndent (f: _ -> Context) (ctx: Context) = atIndentLevel true ctx.Column f ctx

let tryIndentOfLastBody (ctx: Context) : int option =
    let lastCodeOrUnIndent: WriterEvent option =
        ctx.WriterEvents.ToRevSeq()
        |> Seq.tryFind (fun e ->
            match e with
            | UnIndentBy _
            | WriteLineInsideStringConst -> true
            // Not code: `(* comment *)` after the body has a space on either side.
            | Write text -> not (System.String.IsNullOrWhiteSpace text)
            | _ -> false
        )

    match lastCodeOrUnIndent with
    | Some(UnIndentBy amount) -> Some amount
    | _ -> None

let isConfirmedMultiline (ctx: Context) : bool =
    match ctx.WriterModel.Mode with
    | ConfirmedMultiline -> true
    | _ -> false

let (+>) (ctx: Context -> Context) (f: _ -> Context) x =
    let y = ctx x
    if isConfirmedMultiline y then y else f y

let indentWithoutBody (f: Context -> Context) (ctx: Context) : Context =
    (indent +> f +> writerEvent (RestoreIndent ctx.WriterModel.Indent)) ctx

let (!-) (str: string) = writerEvent (Write str)
let writeTrivia (s: string) = writerEvent (WriteTrivia s)

let coli f' (c: 'T seq) f (ctx: Context) =
    let mutable tryPick = true
    let mutable st = ctx
    let mutable i = 0
    let e = c.GetEnumerator()

    while e.MoveNext() do
        if tryPick then tryPick <- false else st <- f' st

        st <- f i e.Current st
        i <- i + 1

    st

let col f' (c: 'T seq) f (ctx: Context) =
    let mutable tryPick = true
    let mutable st = ctx
    let e = c.GetEnumerator()

    while e.MoveNext() do
        if tryPick then tryPick <- false else st <- f' st
        st <- f e.Current st

    st

// Similar to col but pass the item of 'T to f' as well
let colEx f' (c: 'T seq) f (ctx: Context) =
    let mutable tryPick = true
    let mutable st = ctx
    let e = c.GetEnumerator()

    while e.MoveNext() do
        if tryPick then tryPick <- false else st <- f' e.Current st
        st <- f e.Current st

    st

let colPost f2 f1 (c: 'T seq) f (ctx: Context) =
    if Seq.isEmpty c then ctx else f2 (col f1 c f ctx)

let colPre f2 f1 (c: 'T seq) f (ctx: Context) =
    if Seq.isEmpty c then ctx else col f1 c f (f2 ctx)

let opt (f': Context -> _) o f (ctx: Context) =
    match o with
    | Some x -> f' (f x ctx)
    | None -> ctx

let optSingle f o ctx =
    match o with
    | Some x -> f x ctx
    | None -> ctx

let optPre (f2: _ -> Context) (f1: Context -> _) o f (ctx: Context) =
    match o with
    | Some x -> f1 (f x (f2 ctx))
    | None -> ctx

let getListOrArrayExprSize ctx maxWidth xs =
    match ctx.Config.ArrayOrListMultilineFormatter with
    | MultilineFormatterType.CharacterWidth -> Size.CharacterWidth maxWidth
    | MultilineFormatterType.NumberOfItems -> Size.NumberOfItems(List.length xs, ctx.Config.MaxArrayOrListNumberOfItems)

let getRecordSize ctx fields =
    match ctx.Config.RecordMultilineFormatter with
    | MultilineFormatterType.CharacterWidth -> Size.CharacterWidth ctx.Config.MaxRecordWidth
    | MultilineFormatterType.NumberOfItems -> Size.NumberOfItems(List.length fields, ctx.Config.MaxRecordNumberOfItems)

let ifElse b (f1: Context -> Context) f2 (ctx: Context) = if b then f1 ctx else f2 ctx

let ifElseCtx cond (f1: Context -> Context) f2 (ctx: Context) = if cond ctx then f1 ctx else f2 ctx

let onlyIf cond f ctx = if cond then f ctx else ctx

let onlyIfCtx cond f ctx = if cond ctx then f ctx else ctx

let onlyIfNot cond f ctx = if cond then ctx else f ctx

let rep n (f: Context -> Context) (ctx: Context) =
    [ 1..n ] |> List.fold (fun c _ -> f c) ctx

// Separator functions
let sepNone = id
let sepDot = !-"."

let sepSpace (ctx: Context) =
    if ctx.WriterModel.IsDummy then
        (!-" ") ctx
    else

    match lastWriteEventOnLastLine ctx with
    | Some w when (String.endsWithOrdinal " " w || String.endsWithOrdinal Environment.NewLine w) -> ctx
    | None -> ctx
    | _ -> (!-" ") ctx

// add actual spaces until the target column is reached, regardless of previous content
// use with care
let addFixedSpaces (targetColumn: int) (ctx: Context) : Context =
    let delta = targetColumn - ctx.Column
    onlyIf (delta > 0) (rep delta (!-" ")) ctx

let sepNln = writerEvent WriteLine

// Use a different WriteLine event to indicate that the newline was introduces due to trivia
// This is later useful when checking if an expression was multiline when checking for ColMultilineItem
let sepNlnForTrivia = writerEvent WriteLineBecauseOfTrivia

let sepNlnUnlessLastEventIsNewline (ctx: Context) =
    if lastWriteEventIsNewline ctx then ctx else sepNln ctx

let sepStar = sepSpace +> !-"* "
let sepEq = !-" ="
let sepEqFixed = !-"="
let sepArrow = !-" -> "
let sepArrowRev = !-" <- "
let sepBar = !-"| "
let sepTwoSpaces: Context -> Context = !-"  "

let addSpaceIfSpaceAroundDelimiter (ctx: Context) =
    onlyIf ctx.Config.SpaceAroundDelimiter sepSpace ctx

let addSpaceIfSpaceAfterComma (ctx: Context) =
    onlyIf ctx.Config.SpaceAfterComma sepSpace ctx

let sepOpenLFixed = !-"["

let sepCloseLFixed = !-"]"

let sepOpenAnonRecdFixed = !-"{|"
let sepOpenT = !-"("

let sepCloseT = !-")"

let wordAnd = sepSpace +> !-"and "
let wordAndFixed = !-"and"

let shortExpressionWithFallback
    (shortExpression: Context -> Context)
    (fallbackExpression: Context -> Context)
    (lastColumn: int)
    (ctx: Context)
    : Context
    =
    let withMode (mode: WriteModelMode) (ctx: Context) : Context =
        { ctx with
            WriterModel = { ctx.WriterModel with Mode = mode }
        }

    // Whether the attempt that set the mode did not fit.
    let isOver (ctx: Context) : bool =
        match ctx.WriterModel.Mode with
        | Standard
        | Dummy -> false
        | ConfirmedMultiline -> true
        // The page width is compared as well, because it can change during the attempt.
        | ShortExpression lastColumn -> ctx.Column > min lastColumn ctx.Config.MaxLineLength

    // Attempts nest, and only the call stack knows how: each call holds the mode of the attempt around it.
    match ctx.WriterModel.Mode with
    | _ when isOver ctx -> ctx
    | ShortExpression outer when lastColumn >= outer ->
        // The attempt around this one is at least as strict, so its limit is the one to keep: the mode stays as it is.
        // On a page of 40 wide, the call stops at 40, and the sum in it would be allowed up to 118:
        //     let total = compute (first + second) (third + fourth)
        // When the short expression does not fit, the attempt around this one is over, and that one rolls back.
        // So there is no fallback here. This holds as long as a fallback is never the shorter of the two.
        shortExpression ctx
    | outerMode ->

    let snapshot: EventNode = ctx.WriterEvents.CreateBackupPoint()
    let result: Context = shortExpression (withMode (ShortExpression lastColumn) ctx)
    // The attempt is done, so the mode of the one around it goes back.
    let restored: Context = withMode outerMode result

    if not (isOver result) || isOver restored then
        // It fits, or it is too long for the attempt around this one as well, and then that one rolls back.
        // On a page of 40 wide, neither the call nor the binding fits:
        //     let total = compute (first + second) (third // <- column 43
        // As above, this holds as long as a fallback is never the shorter of the two.
        restored
    else

    // Only this attempt is over. The one around it, if any, may still fit with the fallback.
    // With `fsharp_max_infix_operator_expression = 15` the comparison is too wide, and the binding is not:
    //     let total = check (first.Name = second.Name)
    ctx.WriterEvents.RollbackTo(snapshot)
    // `ctx` is from before the attempt, so it still has the mode of the one around it.
    fallbackExpression ctx

let isShortExpression maxWidth (shortExpression: Context -> Context) fallbackExpression (ctx: Context) =
    // Any setting can be as large as an int gets.
    let lastColumn: int = ctx.Column + min maxWidth (Int32.MaxValue - ctx.Column)
    shortExpressionWithFallback shortExpression fallbackExpression lastColumn ctx

let expressionFitsOnRestOfLine expression fallbackExpression (ctx: Context) =
    shortExpressionWithFallback expression fallbackExpression ctx.Config.MaxLineLength ctx

let isSmallExpression size (smallExpression: Context -> Context) fallbackExpression (ctx: Context) =
    match size with
    | CharacterWidth maxWidth -> isShortExpression maxWidth smallExpression fallbackExpression ctx
    | NumberOfItems(items, maxItems) ->

    if items > maxItems then
        fallbackExpression ctx
    else
        expressionFitsOnRestOfLine smallExpression fallbackExpression ctx

let leadingExpressionResult leadingExpression continuationExpression (ctx: Context) =
    let lineCountBefore, columnBefore =
        ctx.WriterModel.LineCount, ctx.WriterModel.Column

    let contextAfterLeading = leadingExpression ctx

    let lineCountAfter, columnAfter =
        contextAfterLeading.WriterModel.LineCount, contextAfterLeading.WriterModel.Column

    continuationExpression ((lineCountBefore, columnBefore), (lineCountAfter, columnAfter)) contextAfterLeading

let leadingExpressionIsMultiline (leadingExpression: Context -> Context) continuationExpression (ctx: Context) =
    let snapshotNode = ctx.WriterEvents.CreateBackupPoint()

    let contextAfterLeading = leadingExpression ctx

    // Walk from snapshot forward to check for WriteLine events,
    // skipping leading trivia/comments/newlines blocks.
    let startNode =
        if isNull snapshotNode then
            ctx.WriterEvents.Head
        else
            snapshotNode.Next

    let hasWriteLineEventsAfterExpression =
        let mutable current = startNode
        let mutable skipping = true
        let mutable found = false

        while not (isNull current) && not found do
            let ev = current.Event

            if skipping then
                match ev with
                | CommentOrDefineEvent _
                | WriteLine
                | EmptyWrite -> current <- current.Next
                | _ ->
                    skipping <- false
                    // re-check this node
                    match ev with
                    | WriteLine -> found <- true
                    | _ -> current <- current.Next
            else
                match ev with
                | WriteLine -> found <- true
                | _ -> current <- current.Next

        found

    continuationExpression hasWriteLineEventsAfterExpression contextAfterLeading

[<Struct>]
type LongExpressionLayout =
    | IndentAndUnindent
    | DoubleIndentAndUnindent
    | NewlineOnly

/// Walk backward from a node, skipping events that don't represent user-visible content
/// (restore/unindent/indent events that unwind surrounding contexts, and the node markers of debug mode).
/// Returns the node where trailing trivia ends, or null if no trivia is found.
let findTrailingTriviaNewline (events: EventList) : EventNode =
    let mutable current = events.Tail

    // Skip past trailing non-content events (restore, unindent, indent, newlines from the outer context)
    while not (isNull current)
          && (
              match current.Event with
              | RestoreIndent _
              | RestoreAtColumn _
              | UnIndentBy _
              | IndentBy _
              | NodeStart _
              | NodeEnd _
              | WriteLine -> true
              | _ -> false
          ) do
        current <- current.Prev

    if isNull current then
        null
    else

    match current.Event with
    | WriteLineBecauseOfTrivia ->
        let mutable check = current.Prev
        let mutable foundTrivia = false

        while not (isNull check) && not foundTrivia do
            match check.Event with
            // Block comment internals — keep walking
            | WriteLineInsideTrivia -> check <- check.Prev
            // An earlier unindentWithTriviaAwareness put its UnIndentBy between the trivia and this newline,
            // and debug mode marks the nodes that closed in between. A second scope that closes at the same
            // trivia still finds the newline.
            | UnIndentBy _
            | IndentBy _
            | RestoreIndent _
            | RestoreAtColumn _
            | NodeStart _
            | NodeEnd _ -> check <- check.Prev
            // Single-line comment, block comment, XML doc, or directive
            | WriteTrivia _ -> foundTrivia <- true
            // Hit something that isn't part of trivia — stop
            | _ -> check <- null

        if foundTrivia then current else null
    | _ -> null

let indentBeforeTriviaOr (fallback: Context -> Context) (ctx: Context) : Context =
    let indentAmount = ctx.Config.IndentSize
    let triviaNewline = findTrailingTriviaNewline ctx.WriterEvents

    if isNull triviaNewline then
        fallback ctx
    else

    // Walk back from the newline to the start of the trivia block.
    let mutable start = triviaNewline

    while not (isNull start.Prev)
          && (
              match start.Prev.Event with
              | WriteTrivia _
              | WriteLineInsideTrivia
              | WriteLineBecauseOfTrivia -> true
              | _ -> false
          ) do
        start <- start.Prev

    // The trivia and the line it starts both need the indent.
    ctx.WriterEvents.InsertBefore(start, IndentBy indentAmount) |> ignore

    { ctx with
        WriterModel = WriterModel.update ctx.Config.MaxLineLength (IndentBy indentAmount) ctx.WriterModel
    }

let indentWithTriviaAwareness (ctx: Context) : Context = indentBeforeTriviaOr indent ctx

let indentSepNlnWithTriviaAwareness (ctx: Context) : Context =
    indentBeforeTriviaOr (indent +> sepNln) ctx

let atIndentAfterNewline (ctx: Context) : Context =
    let m: WriterModel = ctx.WriterModel
    let indentAfterNewline: int = max m.Indent m.AtColumn

    if m.Column = indentAfterNewline && m.Indent = indentAfterNewline then
        ctx
    else

    { ctx with
        WriterModel =
            { m with
                Indent = indentAfterNewline
                Column = indentAfterNewline
            }
    }

/// Take out a newline that trivia wrote and write `newline` at the end of the events instead, so the line after
/// the trivia starts at the indentation of this moment.
let replaceTriviaNewline (newline: WriterEvent) (triviaNewline: EventNode) (ctx: Context) : Context =
    ctx.WriterEvents.Remove(triviaNewline)
    ctx.WriterEvents.Append(newline) |> ignore
    atIndentAfterNewline ctx

/// How to start a new line after what `ctx` ends with. When trivia already ended the line, its newline is replaced
/// by an ordinary one, which `leadingExpressionIsMultiline` counts. The events that open a scope hide the newline
/// of the trivia, so ask before opening one.
let newLineAfter (ctx: Context) : Context -> Context =
    let triviaNewline: EventNode =
        if not (lastWriteEventIsNewline ctx) then
            null
        else
            findTrailingTriviaNewline ctx.WriterEvents

    if isNull triviaNewline then
        sepNlnUnlessLastEventIsNewline
    else
        replaceTriviaNewline WriteLine triviaNewline

let sepNlnWithTriviaAwareness (ctx: Context) : Context = newLineAfter ctx ctx

let onNewLineAtColumn (column: int) (f: Context -> Context) (ctx: Context) : Context =
    atIndentLevel false column (newLineAfter ctx +> f) ctx

let unindentWithTriviaAwareness (ctx: Context) =
    let unindentAmount = ctx.Config.IndentSize
    let triviaNewline = findTrailingTriviaNewline ctx.WriterEvents

    if isNull triviaNewline then
        writerEvent (UnIndentBy unindentAmount) ctx
    else

    // The trivia newline was written inside whatever scopes the content opened, and the events after
    // it are those scopes unwinding. An `atCurrentColumn` scope clamps the indent to its column and
    // restores the old indent on exit, so an UnIndentBy spliced in front of the newline would be
    // undone before the next line is written. See https://github.com/fsprojects/fantomas/issues/3481.
    // Move the newline past the unwinding events instead, with the UnIndentBy right before it, so the
    // line after the trivia starts at the unindented column.
    writerEvent (UnIndentBy unindentAmount) ctx
    |> replaceTriviaNewline WriteLineBecauseOfTrivia triviaNewline

let indentSepNlnUnindent f =
    indentSepNlnWithTriviaAwareness +> f +> unindentWithTriviaAwareness

let sepNlnUnindentedBody (f: Context -> Context) : Context -> Context =
    sepNln +> f +> writerEvent (UnIndentBy 0)

let expressionExceedsPageWidthWithLayout (layout: LongExpressionLayout) (addSpaceBefore: bool) expr (ctx: Context) =
    let short: Context -> Context = if addSpaceBefore then sepSpace +> expr else expr

    let indented (f: Context -> Context) : Context -> Context =
        indent +> f +> unindentWithTriviaAwareness

    let long: Context -> Context =
        match layout with
        | NewlineOnly -> sepNln +> expr
        | IndentAndUnindent -> indented (sepNln +> expr)
        | DoubleIndentAndUnindent -> indented (indented (sepNln +> expr))

    expressionFitsOnRestOfLine short long ctx

let autoIndentAndNlnIfExpressionExceedsPageWidth expr (ctx: Context) =
    expressionExceedsPageWidthWithLayout IndentAndUnindent false expr ctx

let sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth expr (ctx: Context) =
    expressionExceedsPageWidthWithLayout IndentAndUnindent true expr ctx

let sepSpaceOrDoubleIndentAndNlnIfExpressionExceedsPageWidth expr (ctx: Context) =
    expressionExceedsPageWidthWithLayout DoubleIndentAndUnindent true expr ctx

let isStroustrupStyleExpr (config: FormatConfig) (e: Expr) : bool =
    let isStroustrupKind: bool =
        match e with
        | Expr.Record _
        | Expr.AnonStructRecord _
        | Expr.ObjExpr _
        | Expr.ArrayOrList _ -> config.IsStroustrupStyle
        | Expr.NamedComputation _ -> not config.NewlineBeforeMultilineComputationExpression
        | _ -> false

    isStroustrupKind && not (Expr.Node e).HasContentBefore

let isStroustrupStyleType (config: FormatConfig) (t: Type) : bool =
    match t with
    | Type.AnonRecord node -> config.IsStroustrupStyle && not node.HasContentBefore
    | _ -> false

let sepSpaceOrIndentAndNlnIfExceedsPageWidthUnlessStroustrup
    (isStroustrup: bool)
    (f: Context -> Context)
    (ctx: Context)
    : Context
    =
    if isStroustrup && not (hasWriteBeforeNewlineContent ctx) then
        (sepSpace +> f) ctx
    else
        sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth f ctx

let sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup f (expr: Expr) (ctx: Context) =
    sepSpaceOrIndentAndNlnIfExceedsPageWidthUnlessStroustrup (isStroustrupStyleExpr ctx.Config expr) (f expr) ctx

let sepSpaceOrIndentAndNlnIfTypeExceedsPageWidthUnlessStroustrup f (t: Type) (ctx: Context) =
    sepSpaceOrIndentAndNlnIfExceedsPageWidthUnlessStroustrup (isStroustrupStyleType ctx.Config t) (f t) ctx

let autoNlnIfExpressionExceedsPageWidth expr (ctx: Context) =
    expressionExceedsPageWidthWithLayout NewlineOnly false expr ctx

let futureNlnCheckMem (f, ctx: Context) =
    if ctx.WriterModel.IsDummy then
        (false, false)
    else

    let dummyResult: Context = ctx.WithDummy(f)
    let isMultiline = dummyResult.WriterModel.LineCount > ctx.WriterModel.LineCount
    let isLong = dummyResult.Column > ctx.Config.MaxLineLength
    isMultiline, isLong

let futureNlnCheck f (ctx: Context) =
    let isMultiLine, isLong = futureNlnCheckMem (f, ctx)
    isMultiLine || isLong

let indentPast (column: int) (f: Context -> Context) (ctx: Context) : Context =
    // Nothing is written yet, so this is where a fresh line lands if `f` indents once and
    // breaks right here.
    let freshLineColumn: int = ctx.WithDummy(indent +> sepNln).Column

    if freshLineColumn > column then
        f ctx
    else

    // One whole level at a time, so every column stays a multiple of the indent size.
    let levels: int = (column - freshLineColumn) / ctx.Config.IndentSize + 1

    (rep levels indent +> f +> rep levels unindentWithTriviaAwareness) ctx

let exceedsWidth maxWidth f (ctx: Context) =
    let dummyResult: Context = ctx.WithDummy(f)

    dummyResult.WriterModel.LineCount > ctx.WriterModel.LineCount
    || (dummyResult.Column - ctx.Column) > maxWidth
    || ctx.Column > ctx.Config.MaxLineLength

/// Similar to col, skip auto newline for index 0
let colAutoNlnSkip0i f' (c: 'T seq) f (ctx: Context) =
    coli
        f'
        c
        (fun i c ->
            if i = 0 then
                f i c
            else
                autoNlnIfExpressionExceedsPageWidth (f i c)
        )
        ctx

let colAutoNlnSkip0 f' c f = colAutoNlnSkip0i f' c (fun _ -> f)

let sepSpaceBeforeClassConstructor ctx =
    if ctx.Config.SpaceBeforeClassConstructor then
        sepSpace ctx
    else
        ctx

let sepColon (ctx: Context) =
    let defaultExpr = if ctx.Config.SpaceBeforeColon then !-" : " else !-": "

    if ctx.WriterModel.IsDummy then
        defaultExpr ctx
    else

    match lastWriteEventOnLastLine ctx with
    | Some w when String.endsWithOrdinal " " w -> !- ": " ctx
    | None -> !- ": " ctx
    | _ -> defaultExpr ctx

let sepColonFixed = !-":"

let sepColonWithSpacesFixed = !-" : "

let sepCommaFixed: Context -> Context = !-","

let sepComma (ctx: Context) =
    if ctx.Config.SpaceAfterComma then
        !- ", " ctx
    else
        !- "," ctx

let sepSemi (ctx: Context) =
    let {
            Config = {
                         SpaceBeforeSemicolon = before
                         SpaceAfterSemicolon = after
                     }
        } =
        ctx

    let separator: Context -> Context =
        match before, after with
        | false, false -> !-";"
        | true, false -> !-" ;"
        | false, true -> !-"; "
        | true, true -> !-" ; "

    separator ctx

let ifAlignOrStroustrupBrackets f g =
    ifElseCtx
        (fun ctx ->
            match ctx.Config.MultilineBracketStyle with
            | Aligned
            | Stroustrup -> true
            | Cramped -> false
        )
        f
        g

let sepNlnWhenWriteBeforeNewlineNotEmptyOr fallback (ctx: Context) =
    if hasWriteBeforeNewlineContent ctx then
        sepNln ctx
    else
        fallback ctx

let sepNlnWhenWriteBeforeNewlineNotEmpty =
    sepNlnWhenWriteBeforeNewlineNotEmptyOr sepNone

let sepSpaceUnlessWriteBeforeNewlineNotEmpty (ctx: Context) =
    if hasWriteBeforeNewlineContent ctx then
        ctx
    else
        sepSpace ctx

let autoIndentAndNlnWhenWriteBeforeNewlineNotEmpty (f: Context -> Context) (ctx: Context) =
    if hasWriteBeforeNewlineContent ctx then
        indentSepNlnUnindent f ctx
    else
        f ctx

let indentSepNlnUnindentUnlessStroustrup f (e: Expr) (ctx: Context) =
    let shouldUseStroustrup =
        let isArrayOrListWithHashDirectiveBeforeClosingBracket () =
            match e with
            | Expr.ArrayOrList node ->
                node.Closing.ContentBefore
                |> Seq.forall (fun x ->
                    match x.Content with
                    | TriviaContent.Directive _ -> false
                    | _ -> true
                )
            | _ -> true

        let namedComputationNameFitsOnOneLine () =
            // When NewlineBeforeMultilineComputationExpression = false, the CE is treated as Stroustrup-style:
            // the opening brace stays on the same line as the name expression.
            // But if the name expression itself is multiline (e.g. its argument list wraps), the closing
            // ')' lands at the global indent level (e.g. column 0), violating the offside rule for the
            // surrounding let binding.  In that case we must fall back to indent + newline. See #3155.
            match e with
            | Expr.NamedComputation node -> not (futureNlnCheck (f node.Name) ctx)
            | _ -> true

        isStroustrupStyleExpr ctx.Config e
        && not (hasWriteBeforeNewlineContent ctx)
        && isArrayOrListWithHashDirectiveBeforeClosingBracket ()
        && namedComputationNameFitsOnOneLine ()

    if shouldUseStroustrup then
        f e ctx
    else
        indentSepNlnUnindent (f e) ctx

let autoIndentAndNlnTypeUnlessStroustrup f (t: Type) (ctx: Context) =
    let shouldUseStroustrup =
        isStroustrupStyleType ctx.Config t && not (hasWriteBeforeNewlineContent ctx)

    if shouldUseStroustrup then
        f t ctx
    else
        autoIndentAndNlnIfExpressionExceedsPageWidth (f t) ctx

let autoIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup f (e: Expr) (ctx: Context) =
    let isStroustrup =
        isStroustrupStyleExpr ctx.Config e && not (hasWriteBeforeNewlineContent ctx)

    if isStroustrup then
        f e ctx
    else
        autoIndentAndNlnIfExpressionExceedsPageWidth (f e) ctx

[<NoComparison; NoEquality>]
type ColMultilineItem =
    | ColMultilineItem of
        // current expression
        expr: (Context -> Context) *
        // sepNln of current item
        sepNln: (Context -> Context)

[<NoComparison>]
type ColMultilineItemsState =
    {
        LastBlockMultiline: bool
        Context: Context
    }

/// Checks if the events of an expression produces multiple lines of by user code.
/// Leading or trailing trivia will not be counted as such.
let isMultilineItem (expr: Context -> Context) (ctx: Context) : bool * Context =
    let snapshotNode = ctx.WriterEvents.CreateBackupPoint()
    let nextCtx = expr ctx

    // Walk from snapshot forward, skipping leading trivia/newlines,
    // then check for WriteLine/WriteLineInsideStringConst.
    let startNode =
        if isNull snapshotNode then
            ctx.WriterEvents.Head
        else
            snapshotNode.Next

    let isExpressionMultiline =
        let mutable current = startNode
        let mutable skipping = true
        let mutable found = false

        while not (isNull current) && not found do
            let ev = current.Event

            if skipping then
                match ev with
                | CommentOrDefineEvent _
                | WriteLine
                | WriteLineBecauseOfTrivia -> current <- current.Next
                | _ -> skipping <- false
            else
                match current.Event with
                | WriteLine
                | WriteLineInsideStringConst -> found <- true
                | _ -> current <- current.Next

        found

    isExpressionMultiline, nextCtx

let colWithNlnWhenItemIsMultiline (items: ColMultilineItem list) (ctx: Context) : Context =
    match items with
    | [] -> ctx
    | [ (ColMultilineItem(expr, _)) ] -> expr ctx
    | ColMultilineItem(initialExpr, _) :: items ->

    let result =
        // The first item can be written as is.
        let initialIsMultiline, initialCtx = isMultilineItem initialExpr ctx

        let itemsState =
            {
                Context = initialCtx
                LastBlockMultiline = initialIsMultiline
            }

        let rec loop (acc: ColMultilineItemsState) (items: ColMultilineItem list) =
            match items with
            | [] -> acc.Context
            | ColMultilineItem(expr, sepNlnItem) :: rest ->

            // Optimistic path: assume the item (or its predecessor) is multiline,
            // so emit an extra blank line separator before running the expression.
            // If both turn out to be single-line, we roll back and replay without the extra blank line.
            let backupPoint = acc.Context.WriterEvents.CreateBackupPoint()

            let ctxAfterNln =
                (ifElseCtx
                    hasBlankLineBeforeLastWrite
                    sepNone // don't add extra newline if there already is a full blank line at the end of the stream.
                    sepNlnUnlessLastEventIsNewline // trivia may have already produced a newline
                 +> sepNlnItem)
                    acc.Context

            let isMultiline, nextCtx = isMultilineItem expr ctxAfterNln

            let nextCtx =
                if not isMultiline && not acc.LastBlockMultiline then
                    // Both the previous and current items are single-line.
                    // The optimistic blank line was wrong — roll back those events
                    // and replay with just the regular separator.
                    acc.Context.WriterEvents.RollbackTo(backupPoint)
                    (sepNlnUnlessLastEventIsNewline +> expr) acc.Context
                else
                    nextCtx

            loop
                {
                    Context = nextCtx
                    LastBlockMultiline = isMultiline
                }
                rest

        loop itemsState items

    result

let colWithNlnWhenItemIsMultilineUsingConfig (items: ColMultilineItem list) (ctx: Context) =
    if ctx.Config.BlankLinesAroundNestedMultilineExpressions then
        colWithNlnWhenItemIsMultiline items ctx
    else
        col sepNlnUnlessLastEventIsNewline items (fun (ColMultilineItem(expr, _)) -> expr) ctx
