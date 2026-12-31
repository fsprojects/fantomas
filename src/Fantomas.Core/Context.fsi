/// The helpers in this module are illustrated, with the events they emit and the code they produce,
/// in src/Fantomas.Core.Tests/CodePrinterHelperFunctionsTests.fs. Read that file before this one.
module internal Fantomas.Core.Context

open Fantomas.FCS.Text
open Fantomas.Core.SyntaxOak

// =============================================================================
// Types
// =============================================================================

type Size =
    | CharacterWidth of maxWidth: Num
    | NumberOfItems of items: Num * maxItems: Num

[<Struct>]
type WriteModelMode =
    | Standard
    | Dummy
    /// A one-line attempt, over at a new line, or once something is written past `lastColumn` or the page width.
    /// Attempts nest, and this is the strictest limit of all that are going on: what fits here fits the others.
    /// The others are not in the context, `shortExpressionWithFallback` holds the mode it found and puts it back.
    | ShortExpression of lastColumn: int
    /// A one-line attempt that did not fit. Nothing written counts any more: the attempt that started it
    /// rolls it back, or the one around that when it is over as well.
    | ConfirmedMultiline

type WriterModel =
    {
        /// number of lines produced so far
        LineCount: int
        /// current indentation
        Indent: int
        /// helper indentation information, if AtColumn > Indent after NewLine, Indent will be set to AtColumn
        AtColumn: int
        /// text to be written before next newline
        WriteBeforeNewline: string
        /// Dummy is the probing writer used by `WithDummy` and the helpers built on it (`futureNlnCheck`, `exceedsWidth`).
        /// ShortExpression is the single-line attempt made by `isShortExpression` and `expressionFitsOnRestOfLine`.
        Mode: WriteModelMode
        /// current length of last line of output
        Column: int
    }

    member IsDummy: bool

[<System.Diagnostics.DebuggerDisplay("\"{Dump()}\""); NoComparison>]
type Context =
    {
        Config: FormatConfig
        WriterModel: WriterModel
        WriterEvents: EventList
        /// Where the cursor inserted by `Trivia.insertCursor` ended up in the output, once the
        /// printer has passed it. Reported as `FormatResult.Cursor` by `dump`.
        FormattedCursor: pos option
        /// When enabled, genNode emits NodeStart/NodeEnd WriterEvents around each Oak node.
        /// Only used by CodeFormatter.GetWriterEventsAsync for diagnostic output.
        DebugMode: bool
    }

    /// Initialize with a string writer and use space as delimiter
    static member Default: Context
    static member Create: config: FormatConfig -> Context
    /// Run a probe function in dummy mode for speculative formatting (e.g. futureNlnCheck, exceedsWidth).
    /// Creates a backup point, runs `f` with Mode=Dummy, rolls back the event list,
    /// and returns the resulting context so the caller can inspect WriterModel metadata.
    member WithDummy: f: (Context -> Context) -> Context
    member Column: int

[<NoComparison; NoEqualityAttribute>]
type ColMultilineItem = | ColMultilineItem of expr: (Context -> Context) * sepNln: (Context -> Context)

// =============================================================================
// Core event machinery
// =============================================================================

/// This adds a WriterEvent to the Context.
/// One event could potentially be split up into multiple events.
/// The event is also being processed in the WriterModel of the Context.
val writerEvent: e: WriterEvent -> ctx: Context -> Context
val dump: isSelection: bool -> ctx: Context -> FormatResult
val dumpEvents: ctx: Context -> WriterEvent array

/// True once a short expression is known not to fit, after which nothing more needs writing.
val isConfirmedMultiline: ctx: Context -> bool
/// Function composition operator
val (+>): ctx: (Context -> Context) -> f: (Context -> Context) -> x: Context -> Context
val (!-): str: string -> (Context -> Context)
val writeTrivia: s: string -> (Context -> Context)

// =============================================================================
// Indentation
// =============================================================================

/// Indent one more level based on configuration
val indent: ctx: Context -> Context
/// Unindent one more level based on configuration
val unindent: ctx: Context -> Context
/// Apply function f at an absolute indent level (use with care)
val atIndentLevel: alsoSetIndent: bool -> level: int -> f: (Context -> Context) -> ctx: Context -> Context
/// Set minimal indentation (`atColumn`) at current column position - next newline will be indented on `max indent atColumn`
/// Example:
/// { X = // indent=0, atColumn=2
///     "some long string" // indent=4, atColumn=2
///   Y = 1 // indent=0, atColumn=2
/// }
/// `atCurrentColumn` was called on `X`, then `indent` was called, but "some long string" have indent only 4, because it is bigger than `atColumn` (2).
val atCurrentColumn: f: (Context -> Context) -> ctx: Context -> Context
/// Write everything at current column indentation, set `indent` and `atColumn` on current column position
/// Example (same as above):
/// { X = // indent=2, atColumn=2
///       "some long string" // indent=6, atColumn=2
///   Y = 1 // indent=2, atColumn=2
/// }
/// `atCurrentColumn` was called on `X`, then `indent` was called, "some long string" have indent 6, because it is indented from `atCurrentColumn` pos (2).
val atCurrentColumnIndent: f: (Context -> Context) -> ctx: Context -> Context
/// How many columns in is the body that the output ends with? `None` when it does not end in a body on
/// lines of its own. Only the printer knows where a body landed:
///
/// fun x -> x // None, on the line of its arrow
///
/// fun x ->
///     f x // Some 4
///
/// The answer is the amount of the `unindent` after the last code, so an `unindent` there means that a
/// body ended. `sepNlnUnindentedBody` and `indentWithoutBody` are for the places where that is not so by itself.
val tryIndentOfLastBody: ctx: Context -> int option
/// `indent +> f +> unindent` for a level that is no body, so `tryIndentOfLastBody` does not see it:
///
/// | a
///     // trivia
///     when b -> c // the level is for `when`, the body `c` is on the line of its arrow
val indentWithoutBody: f: (Context -> Context) -> ctx: Context -> Context
/// Run `f`, which indents once and breaks the line, with whole indent levels added in front of
/// it until that fresh line starts past `column`. Nothing is added when it already does.
/// Use it when what `f` writes on the fresh line is offside of whatever starts at `column`: a
/// chain's dot on the column of its head, or a `<` on the column of its left-hand side, both
/// read as a new item there. Unlike `atCurrentColumnIndent` it leaves the indent relative, so
/// every column stays a multiple of the indent size and nothing under `f` is rebased.
val indentPast: column: int -> f: (Context -> Context) -> ctx: Context -> Context

/// Indent before any trailing trivia that ended the line, without adding a newline.
val indentWithTriviaAwareness: ctx: Context -> Context

/// After moving a newline or its indent, set both the indentation and the current column
/// to the greater of `Indent` and `AtColumn`. The model has already counted the newline.
val atIndentAfterNewline: ctx: Context -> Context

/// Indent and open a new line, taking trailing trivia into account.
/// When the emitted content ends with a comment, the indent is spliced in ahead of that comment
/// so it sits at the indented level, and the newline the comment already wrote is reused instead
/// of a second one being added. Without trailing trivia this is plain `indent +> sepNln`.
val indentSepNlnWithTriviaAwareness: ctx: Context -> Context
val indentSepNlnUnindent: f: (Context -> Context) -> (Context -> Context)
/// `indentSepNlnUnindent` for a body that is not indented: `f` starts on the next line, at the current indentation.
/// It ends in an `UnIndentBy 0`, which changes no indentation, so that `tryIndentOfLastBody` gives `Some 0` for it.
val sepNlnUnindentedBody: f: (Context -> Context) -> (Context -> Context)

// =============================================================================
// Separators
// =============================================================================

val sepNone: ('a -> 'a)
val sepDot: (Context -> Context)
val sepSpace: ctx: Context -> Context
val addFixedSpaces: targetColumn: int -> ctx: Context -> Context
val sepNln: (Context -> Context)
val sepNlnForTrivia: (Context -> Context)
val sepNlnUnlessLastEventIsNewline: ctx: Context -> Context
val sepStar: (Context -> Context)
val sepEq: (Context -> Context)
val sepEqFixed: (Context -> Context)
val sepArrow: (Context -> Context)
val sepArrowRev: (Context -> Context)
val sepBar: (Context -> Context)
/// Two spaces, as wide as `sepBar`: from the column of a bar to where the pattern after it starts.
val sepTwoSpaces: (Context -> Context)
val addSpaceIfSpaceAroundDelimiter: ctx: Context -> Context
val addSpaceIfSpaceAfterComma: ctx: Context -> Context
/// opening token of list
val sepOpenLFixed: (Context -> Context)
/// closing token of list
val sepCloseLFixed: (Context -> Context)
/// opening token of anon record
val sepOpenAnonRecdFixed: (Context -> Context)
/// opening token of tuple
val sepOpenT: (Context -> Context)
/// closing token of tuple
val sepCloseT: (Context -> Context)
val wordAnd: (Context -> Context)
val wordAndFixed: (Context -> Context)
val sepSpaceBeforeClassConstructor: ctx: Context -> Context
val sepColon: ctx: Context -> Context
val sepColonFixed: (Context -> Context)
val sepColonWithSpacesFixed: (Context -> Context)
val sepComma: ctx: Context -> Context
/// A comma without the space `sepComma` writes after it, for a comma that ends the line.
val sepCommaFixed: (Context -> Context)
val sepSemi: ctx: Context -> Context

// =============================================================================
// Conditionals and combinators
// =============================================================================

/// b is true, apply f1 otherwise apply f2
val ifElse: b: bool -> f1: (Context -> Context) -> f2: (Context -> Context) -> ctx: Context -> Context

val ifElseCtx:
    cond: (Context -> bool) -> f1: (Context -> Context) -> f2: (Context -> Context) -> ctx: Context -> Context

/// apply f only when cond is true
val onlyIf: cond: bool -> f: ('a -> 'a) -> ctx: 'a -> 'a
val onlyIfCtx: cond: ('a -> bool) -> f: ('a -> 'a) -> ctx: 'a -> 'a
val onlyIfNot: cond: bool -> f: ('a -> 'a) -> ctx: 'a -> 'a
/// Repeat application of a function n times
val rep: n: int -> f: (Context -> Context) -> ctx: Context -> Context

// =============================================================================
// Collection traversal
// =============================================================================

/// Similar to col, and supply index as well
val coli: f': (Context -> Context) -> c: 'T seq -> f: (int -> 'T -> Context -> Context) -> ctx: Context -> Context

/// Process collection - keeps context through the whole processing
/// calls f for every element in sequence and f' between every two elements
/// as a separator. This is a variant that works on typed collections.
val col: f': (Context -> Context) -> c: 'T seq -> f: ('T -> Context -> Context) -> ctx: Context -> Context
val colEx: f': ('T -> Context -> Context) -> c: 'T seq -> f: ('T -> Context -> Context) -> ctx: Context -> Context

/// Similar to col, apply one more function f2 at the end if the input sequence is not empty
val colPost:
    f2: (Context -> Context) ->
    f1: (Context -> Context) ->
    c: 'T seq ->
    f: ('T -> Context -> Context) ->
    ctx: Context ->
        Context

/// Similar to col, apply one more function f2 at the beginning if the input sequence is not empty
val colPre:
    f2: (Context -> Context) ->
    f1: (Context -> Context) ->
    c: 'T seq ->
    f: ('T -> Context -> Context) ->
    ctx: Context ->
        Context

/// Similar to col, skip auto newline for index 0
val colAutoNlnSkip0: f': (Context -> Context) -> c: 'a seq -> f: ('a -> Context -> Context) -> (Context -> Context)

// =============================================================================
// Option handling
// =============================================================================

/// If there is a value, apply f and f' accordingly, otherwise do nothing
val opt: f': (Context -> Context) -> o: 'a option -> f: ('a -> Context -> Context) -> ctx: Context -> Context
/// similar to opt, only takes a single function f to apply when there is a value
val optSingle: f: ('a -> 'b -> 'b) -> o: 'a option -> ctx: 'b -> 'b

/// Similar to opt, but apply f2 at the beginning if there is a value
val optPre:
    f2: (Context -> Context) ->
    f1: (Context -> Context) ->
    o: 'a option ->
    f: ('a -> Context -> Context) ->
    ctx: Context ->
        Context

// =============================================================================
// Speculative formatting / line-length checks
// =============================================================================

val isShortExpression:
    maxWidth: int ->
    shortExpression: (Context -> Context) ->
    fallbackExpression: (Context -> Context) ->
    ctx: Context ->
        Context

val expressionFitsOnRestOfLine:
    expression: (Context -> Context) -> fallbackExpression: (Context -> Context) -> ctx: Context -> Context

val isSmallExpression:
    size: Size ->
    smallExpression: (Context -> Context) ->
    fallbackExpression: (Context -> Context) ->
    ctx: Context ->
        Context

val getListOrArrayExprSize: ctx: Context -> maxWidth: Num -> xs: 'a list -> Size
val getRecordSize: ctx: Context -> fields: 'a list -> Size

/// Unindent that is aware of trailing trivia (comments before closing brackets).
/// If the DLL tail ends with a comment followed by WriteLineBecauseOfTrivia,
/// splice the UnIndentBy before that trailing newline. Otherwise, fall back to normal unindent.
/// Use this rather than `unindent` after an expression that may carry trailing trivia.
val unindentWithTriviaAwareness: ctx: Context -> Context

/// A newline, unless trivia already ended the line. Then the line after that trivia starts at the current
/// indentation, instead of at the one the trivia was written with.
val sepNlnWithTriviaAwareness: ctx: Context -> Context

/// Write `f` on a new line that starts at `column`, as do the lines `f` begins. Trivia that already ended the
/// line is handled as in `sepNlnWithTriviaAwareness`.
val onNewLineAtColumn: column: int -> f: (Context -> Context) -> ctx: Context -> Context

/// Describes how an expression should be laid out when it doesn't fit on a single line.
/// Used by expressionExceedsPageWidthWithLayout to centralize indentation and unindentation logic.
[<Struct>]
type LongExpressionLayout =
    /// indent +> sepNln +> expr +> unindent
    | IndentAndUnindent
    /// indent +> indent +> sepNln +> expr +> unindent +> unindent
    | DoubleIndentAndUnindent
    /// sepNln +> expr (no indentation change)
    | NewlineOnly

/// Try to write the expression on a single line.
/// If it doesn't fit, fall back to the given long layout.
/// `addSpaceBefore`: when true, adds a space before the expression on the short path.
val expressionExceedsPageWidthWithLayout:
    layout: LongExpressionLayout -> addSpaceBefore: bool -> expr: (Context -> Context) -> ctx: Context -> Context

/// try and write the expression on the remainder of the current line
/// add an indent and newline if the expression is longer
val autoIndentAndNlnIfExpressionExceedsPageWidth: expr: (Context -> Context) -> ctx: Context -> Context
val sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth: expr: (Context -> Context) -> ctx: Context -> Context
val sepSpaceOrDoubleIndentAndNlnIfExpressionExceedsPageWidth: expr: (Context -> Context) -> ctx: Context -> Context

val futureNlnCheck: f: (Context -> Context) -> ctx: Context -> bool
/// Probe `f` and report `(isMultiline, isLong)` separately: whether it spans
/// multiple lines, and whether it overflows the right margin. `futureNlnCheck`
/// is `isMultiline || isLong`; callers that care only about multiline layout
/// (not width) use the first component.
val futureNlnCheckMem: f: (Context -> Context) * ctx: Context -> bool * bool
/// similar to futureNlnCheck but validates whether the expression is going over the given
/// max width, measured from the current column
val exceedsWidth: maxWidth: int -> f: (Context -> Context) -> ctx: Context -> bool

// =============================================================================
// Leading expression inspection
// =============================================================================

/// provide the line and column before and after the leadingExpression to the continuation expression
val leadingExpressionResult:
    leadingExpression: (Context -> Context) ->
    continuationExpression: ((int * int) * (int * int) -> Context -> 'a) ->
    ctx: Context ->
        'a

/// A leading expression is not considered multiline if it has a comment before it.
/// For example
/// let a = 7
/// // foo
/// let b = 8
/// let c = 9
/// The second binding b is not consider multiline.
val leadingExpressionIsMultiline:
    leadingExpression: (Context -> Context) -> continuationExpression: (bool -> Context -> 'a) -> ctx: Context -> 'a

// =============================================================================
// Multiline item handling
// =============================================================================

/// This helper function takes a list of expressions and ranges.
/// If the expression is multiline it will add a newline before and after the expression.
/// Unless it is the first expression in the list, that will never have a leading new line.
/// F.ex.
/// let a = AAAA
/// let b =
///     BBBB
///     BBBB
/// let c = CCCC
///
/// will be formatted as:
/// let a = AAAA
///
/// let b =
///     BBBB
///     BBBBB
///
/// let c = CCCC
val colWithNlnWhenItemIsMultiline: items: ColMultilineItem list -> ctx: Context -> Context
val colWithNlnWhenItemIsMultilineUsingConfig: items: ColMultilineItem list -> ctx: Context -> Context

// =============================================================================
// WriteBeforeNewline-aware helpers
// =============================================================================

val hasWriteBeforeNewlineContent: ctx: Context -> bool
val lastWriteEventIsNewline: ctx: Context -> bool
val sepNlnWhenWriteBeforeNewlineNotEmptyOr: fallback: (Context -> Context) -> ctx: Context -> Context
val sepNlnWhenWriteBeforeNewlineNotEmpty: (Context -> Context)
val sepSpaceUnlessWriteBeforeNewlineNotEmpty: ctx: Context -> Context
val autoIndentAndNlnWhenWriteBeforeNewlineNotEmpty: f: (Context -> Context) -> ctx: Context -> Context

// =============================================================================
// Stroustrup-specific
// =============================================================================

/// Does the bracket of `e` open on the line of what precedes it, as in `fun x -> {`? The kind of
/// expression and the settings decide, unless a comment, directive or blank line above the bracket
/// puts it on a line of its own.
///
/// A line comment behind what precedes it, `fun x -> // comment`, takes the rest of that line too. It
/// is not part of `e`: right before writing the bracket, ask `hasWriteBeforeNewlineContent` as well.
val isStroustrupStyleExpr: config: FormatConfig -> e: Expr -> bool

/// `isStroustrupStyleExpr` for a type, as in `type T = {|`.
val isStroustrupStyleType: config: FormatConfig -> t: Type -> bool

val ifAlignOrStroustrupBrackets: f: (Context -> Context) -> g: (Context -> Context) -> (Context -> Context)

val sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup:
    f: (Expr -> Context -> Context) -> expr: Expr -> ctx: Context -> Context

val sepSpaceOrIndentAndNlnIfTypeExceedsPageWidthUnlessStroustrup:
    f: (Type -> Context -> Context) -> t: Type -> ctx: Context -> Context

val indentSepNlnUnindentUnlessStroustrup: f: (Expr -> Context -> Context) -> e: Expr -> ctx: Context -> Context
val autoIndentAndNlnTypeUnlessStroustrup: f: (Type -> Context -> Context) -> t: Type -> ctx: Context -> Context

val autoIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup:
    f: (Expr -> Context -> Context) -> e: Expr -> ctx: Context -> Context
