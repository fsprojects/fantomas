module internal rec Fantomas.Core.CodePrinter

open System
open Fantomas.Core.Context
open Fantomas.Core.SyntaxOak
open Microsoft.FSharp.Core.CompilerServices

let noBreakInfixOps = set [| "="; ">"; "<"; "%"; "%%" |]
let newLineInfixOps = set [ "|>"; "||>"; "|||>"; ">>"; ">>=" ]

let isFirstCharUppercase (v: string) =
    match Seq.tryHead v with
    | Some c -> Char.IsUpper c
    | None -> false

let rec (|UppercaseType|LowercaseType|) (t: Type) : Choice<unit, unit> =
    let upperOrLower (v: string) =
        if isFirstCharUppercase v then
            UppercaseType
        else
            LowercaseType

    match t with
    | Type.LongIdent node ->
        let lastIdent =
            List.tryFindBack
                (function
                | IdentifierOrDot.Ident _ -> true
                | _ -> false)
                node.Content

        match lastIdent with
        | Some(IdentifierOrDot.Ident ident) -> upperOrLower ident.Text
        | _ -> LowercaseType
    | Type.Var node -> upperOrLower (node.Text.Substring(1))
    | Type.AppPostfix node -> (|UppercaseType|LowercaseType|) node.First
    | Type.AppPrefix node -> (|UppercaseType|LowercaseType|) node.Identifier
    | _ ->
        raise (
            InvariantViolationException(
                $"cannot tell whether this type is uppercase or lowercase: %s{UnionCase.name t}",
                (Type.Node t).Range,
                Triage.dump t
            )
        )

let rec (|UppercaseExpr|LowercaseExpr|) (expr: Expr) =
    let upperOrLower (v: string) =
        if isFirstCharUppercase v then
            UppercaseExpr
        else
            LowercaseExpr

    let lastFragmentInList (identList: IdentListNode) =
        match List.tryLast identList.Content with
        | None
        | Some(IdentifierOrDot.KnownDot _ | IdentifierOrDot.UnknownDot) -> LowercaseExpr
        | Some(IdentifierOrDot.Ident node) -> upperOrLower node.Text

    match expr with
    | Expr.Ident ident -> upperOrLower ident.Text
    | Expr.OptVar node -> lastFragmentInList node.Identifier
    | Expr.Chain node ->
        // The casing that governs `SpaceBefore*Invocation` is the casing of the name the call
        // is made on, which is always the LAST segment — `a.foo(x).Bar` is uppercase because of
        // `Bar`, not `a` or `foo`. The terminal itself carries no name, so it does not take part.
        //
        // In practice only the DotMember arm is ever reached: a chain that has a terminal call
        // always ends in a DotMember (the member being called), and the other shapes are either
        // impossible or answered before we get here — a chain ending in an index is short-
        // circuited by `chainEndsInIndex` in `sepSpaceBeforeParenInFuncInvocation`, and a
        // zero-segment chain only ever exists as the head of another chain. They are kept so
        // the active pattern stays total, and each returns the answer its shape deserves.
        match List.tryLast node.Segments with
        | Some(ChainSegment.DotMember(_, e))
        | Some(ChainSegment.DotApplication(_, e, _)) -> (|UppercaseExpr|LowercaseExpr|) e
        | Some(ChainSegment.DotIndex _) -> LowercaseExpr
        | None -> (|UppercaseExpr|LowercaseExpr|) node.Head
    | Expr.TypeApp node -> (|UppercaseExpr|LowercaseExpr|) node.Identifier
    | Expr.Dynamic node -> (|UppercaseExpr|LowercaseExpr|) node.FuncExpr
    | Expr.DynamicChain node -> (|UppercaseExpr|LowercaseExpr|) node.LeadingExpr
    | Expr.AppSingleParenArg node -> (|UppercaseExpr|LowercaseExpr|) node.FunctionExpr
    | Expr.Paren node -> (|UppercaseExpr|LowercaseExpr|) node.Expr
    | Expr.App node -> (|UppercaseExpr|LowercaseExpr|) node.FunctionExpr
    | Expr.IndexWithoutDot node -> (|UppercaseExpr|LowercaseExpr|) node.Identifier
    | _ ->
        raise (
            InvariantViolationException(
                $"cannot tell whether this expression is uppercase or lowercase: %s{UnionCase.name expr}",
                (Expr.Node expr).Range,
                Triage.dump expr
            )
        )

[<return: Struct>]
let (|ParenExpr|_|) (e: Expr) =
    match e with
    | Expr.Paren _
    | Expr.ParenLambda _
    | Expr.ParenFunctionNameWithStar _
    | Expr.Constant(Constant.Unit _) -> ValueSome e
    | _ -> ValueNone

let genTrivia (node: Node) (trivia: TriviaNode) (ctx: Context) =
    let currentLineContent = ctx.WriterEvents.CurrentLineContent()

    // Some items like #if or Newline should be printed on a newline
    // It is hard to always get this right in CodePrinter, so we detect it based on the current code.
    let addNewline = currentLineContent.Trim().Length > 0

    let addSpace =
        match Seq.tryLast currentLineContent with
        | None -> false
        | Some lastChar -> lastChar <> ' '

    let gen =
        match trivia.Content with
        | LineCommentAfterSourceCode s ->
            let comment: string = if addSpace then " " + s else s
            writerEvent (WriteBeforeNewline comment)
        | BlockComment(comment, before, after) ->
            ifElse (before && addNewline) sepNlnForTrivia sepNone
            +> sepSpace
            +> writeTrivia comment
            +> sepSpace
            +> ifElse after sepNlnForTrivia sepNone
        | CommentOnSingleLine s
        | Directive s -> ifElse addNewline sepNlnForTrivia sepNone +> writeTrivia s +> sepNlnForTrivia
        | CommentOnSingleLineWithLeadingNewlines(n, s) ->
            // n is the number of Newline trivia (blank lines) before the comment.
            // When addNewline is true, we need an extra newline to end the current content line.
            let totalNewlines = n + if addNewline then 1 else 0
            rep totalNewlines sepNlnForTrivia +> writeTrivia s +> sepNlnForTrivia
        | Newline -> (ifElse addNewline (sepNlnForTrivia +> sepNlnForTrivia) sepNlnForTrivia)
        | Cursor ->
            fun ctx ->
                // TODO: this assumes the cursor is placed on the same line as the EndLine of the Node.
                let originalColumnOffset = trivia.Range.EndColumn - node.Range.EndColumn

                let formattedCursor =
                    Fantomas.FCS.Text.Position.mkPos (ctx.WriterModel.LineCount + 1) (ctx.Column + originalColumnOffset)

                { ctx with
                    FormattedCursor = Some formattedCursor
                }

    gen ctx

let recordCursorNode (f: Context -> Context) (node: SingleTextNode) (ctx: Context) : Context =
    match node.TryGetCursor with
    | None -> f ctx
    | Some cursor ->

    // TODO: this currently assume the node fits on a single line.
    // This won't be accurate in case of a multiline string.
    let currentStartLine = ctx.WriterModel.LineCount + 1
    let currentStartColumn = ctx.Column

    let ctxAfter = f ctx

    let formattedCursor =
        let columnOffsetInSource = cursor.Column - node.Range.StartColumn
        Fantomas.FCS.Text.Position.mkPos currentStartLine (currentStartColumn + columnOffsetInSource)

    { ctxAfter with
        FormattedCursor = Some formattedCursor
    }

/// Writes the text of the node and records the editor's cursor in it. The trivia of the node is left to the
/// caller, for code that places it apart from the text, as `genSingleTextNode` would write it right around it.
let genSingleTextNodeText (node: SingleTextNode) : Context -> Context = recordCursorNode (!-node.Text) node

// Most nodes carry no trivia at all. `col` over an empty sequence returns the context unchanged,
// so skipping it is equivalent to `sepNone` and saves allocating an enumerator per node.
let enterNode<'n when 'n :> Node> (n: 'n) =
    if n.HasAnyContentBefore then
        col sepNone n.ContentBefore (genTrivia n)
    else
        sepNone

let leaveNode<'n when 'n :> Node> (n: 'n) =
    if n.HasAnyContentAfter then
        col sepNone n.ContentAfter (genTrivia n)
    else
        sepNone

/// Only a `SingleTextNode` holds the editor's cursor, see `Trivia.insertCursor`.
let recordCursorIfSingleTextNode (n: Node) (f: Context -> Context) (ctx: Context) : Context =
    match n with
    | :? SingleTextNode as node -> recordCursorNode f node ctx
    | _ -> f ctx

let genNode<'n when 'n :> Node> (n: 'n) (f: Context -> Context) (ctx: Context) =
    // The NodeStart/NodeEnd payloads are only ever observed via CodeFormatter.GetWriterEventsAsync.
    // Keep them out of the default path entirely: building them costs a reflection call and a sprintf per node.
    if not ctx.DebugMode then
        // `enterNode n +> recordCursorIfSingleTextNode n f +> leaveNode n`, without composing three closures
        // for every node: each step is skipped once a short expression is known to be multiline.
        let ctx: Context = enterNode n ctx

        if isConfirmedMultiline ctx then
            ctx
        else

        let ctx: Context = recordCursorIfSingleTextNode n f ctx
        if isConfirmedMultiline ctx then ctx else leaveNode n ctx
    else
        // Debug mode only, which only CodeFormatter.GetWriterEventsAsync turns on. The tool never does.
        // fsharpanalyzer: ignore-region-start FANTOMAS-PRINTF-001
        (writerEvent (NodeStart(n.GetType().Name, sprintf "%O" n.Range))
         +> enterNode n
         +> recordCursorIfSingleTextNode n f
         +> leaveNode n
         +> writerEvent (NodeEnd(n.GetType().Name, sprintf "%O" n.Range)))
            ctx
        // fsharpanalyzer: ignore-region-end

let genSingleTextNode (node: SingleTextNode) (ctx: Context) : Context =
    // The most common node by far, and most carry no trivia or cursor: write the text directly.
    if
        not ctx.DebugMode
        && not node.HasAnyContentBefore
        && not node.HasAnyContentAfter
        && node.TryGetCursor.IsNone
    then
        if isConfirmedMultiline ctx then
            ctx
        else
            writerEvent (Write node.Text) ctx
    else
        genNode node (!-node.Text) ctx

// Alternative for genSingleTextNode to avoid a double space when the node has line comment after it.
let genSingleTextNodeWithSpaceSuffix (addSpace: Context -> Context) (node: SingleTextNode) =
    (!-node.Text +> addSpace) |> genNode node

let genSingleTextNodeSuffixDelimiter (node: SingleTextNode) =
    genSingleTextNodeWithSpaceSuffix addSpaceIfSpaceAroundDelimiter node

let genSingleTextNodeWithLeadingDot (node: SingleTextNode) = !- $".%s{node.Text}" |> genNode node

let genMultipleTextsNode (node: MultipleTextsNode) =
    col sepSpace node.Content genSingleTextNode |> genNode node

let genIdentListNodeAux addLeadingDot (iln: IdentListNode) =
    coli
        sepNone
        iln.Content
        (fun idx identOrDot ->
            match identOrDot with
            | IdentifierOrDot.Ident ident ->
                if addLeadingDot && idx = 0 then
                    genSingleTextNodeWithLeadingDot ident +> sepNlnWhenWriteBeforeNewlineNotEmpty
                else
                    genSingleTextNode ident +> sepNlnWhenWriteBeforeNewlineNotEmpty
            | IdentifierOrDot.KnownDot dot -> genSingleTextNode dot
            | IdentifierOrDot.UnknownDot -> sepDot
        )
    |> genNode iln

let genIdentListNode iln = genIdentListNodeAux false iln
let genIdentListNodeWithDot iln = genIdentListNodeAux true iln

let genAccessOpt (nodeOpt: SingleTextNode option) =
    match nodeOpt with
    | None -> sepNone
    | Some node -> genSingleTextNode node +> sepSpace

let genXml (node: XmlDocNode option) =
    match node with
    | None -> sepNone
    | Some node -> col sepNln node.Lines writeTrivia +> sepNln |> genNode node

let addSpaceBeforeParenInPattern (node: IdentListNode) (ctx: Context) =
    node.Content
    |> List.tryFindBack (
        function
        | IdentifierOrDot.Ident node -> not (String.IsNullOrWhiteSpace node.Text)
        | _ -> false
    )
    |> fun identOrDot ->
        match identOrDot with
        | Some(IdentifierOrDot.Ident node) ->
            let parameterValue =
                if Char.IsUpper node.Text.[0] then
                    ctx.Config.SpaceBeforeUppercaseInvocation
                else
                    ctx.Config.SpaceBeforeLowercaseInvocation

            onlyIf parameterValue sepSpace ctx
        | _ -> sepSpace ctx

let genParsedHashDirective (phd: ParsedHashDirectiveNode) =
    let genArg =
        function
        | Choice1Of2(stn) -> genSingleTextNode stn
        | Choice2Of2(idl) -> genIdentListNode idl

    !-"#" +> !-phd.Ident +> sepSpace +> col sepSpace phd.Args genArg |> genNode phd

let genUnit (n: UnitNode) =
    genSingleTextNode n.OpeningParen +> genSingleTextNode n.ClosingParen
    |> genNode n

// genNode will should be called in the caller function.
let genConstant (c: Constant) =
    match c with
    | Constant.FromText n -> genSingleTextNode n
    | Constant.Unit n -> genUnit n
    | Constant.Measure n ->

    (genConstant n.Constant |> genNode (Constant.Node n.Constant))
    +> genSingleTextNode n.Measure.LessThan
    +> genMeasure n.Measure.Measure
    +> genSingleTextNode n.Measure.GreaterThan
    |> genNode n

let genMeasure (measure: Measure) =
    match measure with
    | Measure.Single n -> genSingleTextNode n
    | Measure.Operator n ->
        genMeasure n.LeftHandSide
        +> sepSpace
        +> genSingleTextNode n.Operator
        +> sepSpace
        +> genMeasure n.RightHandSide
        |> genNode n
    | Measure.Divide n ->
        optSingle genMeasure n.LeftHandSide
        +> sepSpace
        +> genSingleTextNode n.Operator
        +> sepSpace
        +> genMeasure n.RightHandSide
        |> genNode n
    | Measure.Power n ->
        genMeasure n.Measure +> genSingleTextNode n.Caret +> genRational n.Exponent
        |> genNode n
    | Measure.Seq n -> col sepSpace n.Measures genMeasure |> genNode n
    | Measure.Multiple n -> genIdentListNode n
    | Measure.Paren n ->
        genSingleTextNode n.OpeningParen
        +> genMeasure n.Measure
        +> genSingleTextNode n.ClosingParen
        |> genNode n

let genRational (rat: RationalConstNode) =
    match rat with
    | RationalConstNode.Integer i -> genSingleTextNode i
    | RationalConstNode.Negate negate -> genSingleTextNode negate.Minus +> genRational negate.Rational
    | RationalConstNode.Rational rationalNode ->

    genSingleTextNode rationalNode.OpeningParen
    +> genSingleTextNode rationalNode.Numerator
    +> genSingleTextNode rationalNode.DivOp
    +> genSingleTextNode rationalNode.Denominator
    +> genSingleTextNode rationalNode.ClosingParen
    |> genNode rationalNode

let genAttributesCore (ats: AttributeNode list) =
    let genAttributeExpr (attr: AttributeNode) =
        match attr.Expr with
        | None -> opt sepColon attr.Target genSingleTextNode +> genIdentListNode attr.TypeName
        | Some e ->
            let argSpacing = if e.HasParentheses then sepNone else sepSpace

            opt sepColon attr.Target genSingleTextNode
            +> genIdentListNode attr.TypeName
            +> argSpacing
            +> genExpr e
        |> genNode attr

    let shortExpression = atCurrentColumn (col sepSemi ats genAttributeExpr)
    let longExpression = atCurrentColumn (col (sepSemi +> sepNln) ats genAttributeExpr)
    ifElse ats.IsEmpty sepNone (expressionFitsOnRestOfLine shortExpression longExpression)

let genOnelinerAttributes (n: MultipleAttributeListNode option) =
    match n with
    | None -> sepNone
    | Some n ->

    let ats =
        List.collect (fun (al: AttributeListNode) -> al.Attributes) n.AttributeLists

    let openingToken =
        List.tryHead n.AttributeLists
        |> Option.map (fun (a: AttributeListNode) -> a.Opening)

    let closingToken =
        List.tryLast n.AttributeLists
        |> Option.map (fun (a: AttributeListNode) -> a.Closing)

    let genAttrs =
        optSingle genSingleTextNode openingToken
        +> genAttributesCore ats
        +> optSingle genSingleTextNode closingToken
        |> genNode n

    ifElse ats.IsEmpty sepNone (genAttrs +> sepSpace)

let genAttributes (node: MultipleAttributeListNode option) =
    match node with
    | None -> sepNone
    | Some node ->

    colPost
        sepNlnUnlessLastEventIsNewline
        sepNln
        node.AttributeLists
        (fun a ->
            genSingleTextNode a.Opening
            +> (genAttributesCore a.Attributes)
            +> genSingleTextNode a.Closing
            +> sepNlnWhenWriteBeforeNewlineNotEmpty
            |> genNode a
        )
    |> genNode node

// The inherit keyword should already be printed by the caller
let genInheritConstructor (ic: InheritConstructor) =
    match ic with
    | InheritConstructor.TypeOnly node -> genType node.Type
    | InheritConstructor.Unit node ->
        genType node.Type
        +> sepSpaceBeforeClassConstructor
        +> genSingleTextNode node.OpeningParen
        +> genSingleTextNode node.ClosingParen
    | InheritConstructor.Paren node ->
        genType node.Type
        +> sepSpaceBeforeClassConstructor
        +> expressionFitsOnRestOfLine (genExpr node.Expr) (genMultilineFunctionApplicationArguments node.Expr)
    | InheritConstructor.Other node ->
        genType node.Type
        +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.Expr)

let mkExprParenNode openingParen e closingParen r =
    ExprParenNode(openingParen, e, closingParen, r) |> Expr.Paren

/// Adds parentheses that are not in the source. This is a last resort, for when the printed code
/// would not parse or would mean something else without them. Always add them with this function, or
/// with `wrapPatternInParentheses`, so their callers are the full list of places where that happens.
let wrapInParentheses (e: Expr) : Expr =
    let range: Fantomas.FCS.Text.range = (Expr.Node e).Range
    let openingParen: SingleTextNode = SingleTextNode("(", range.StartRange)
    let closingParen: SingleTextNode = SingleTextNode(")", range.EndRange)

    match e with
    | Expr.Lambda lambdaNode ->
        // `(fun x -> x)` has a node of its own, and a layout of its own:
        // `fsharp_multi_line_lambda_closing_newline` applies to it.
        ExprParenLambdaNode(openingParen, lambdaNode, closingParen, range)
        |> Expr.ParenLambda
    | _ -> mkExprParenNode openingParen e closingParen range

/// `wrapInParentheses` for a pattern. Its one use, a long tuple in a `let`, is a choice of layout:
/// that code also parses without them.
let wrapPatternInParentheses (p: Pattern) : Pattern =
    let range: Fantomas.FCS.Text.range = (Pattern.Node p).Range

    PatParenNode(SingleTextNode("(", range.StartRange), p, SingleTextNode(")", range.EndRange), range)
    |> Pattern.Paren

let isIfThenElse (e: Expr) =
    match e with
    | Expr.IfThen _
    | Expr.IfThenElif _
    | Expr.IfThenElse _ -> true
    | _ -> false

/// Does this expression end with a construct whose body extends
/// unboundedly to the right (lambda, if-then-else, tuple, ...)?
let rec isOpenEndedExpression (e: Expr) : bool =
    match e with
    | Expr.Lambda _
    | Expr.IfThen _
    | Expr.IfThenElse _
    | Expr.IfThenElif _
    | Expr.Match _
    | Expr.MatchLambda _
    | Expr.TryWith _
    | Expr.TryWithSingleClause _
    | Expr.TryFinally _
    // The body of `let x = 1 in body` is a sequential expression, so anything written
    // after it joins that body instead of ending it. The same holds for a loop body.
    | Expr.CompExprBody _
    | Expr.While _
    | Expr.For _
    | Expr.ForEach _ -> true
    // `lazy`, `yield`, `return`, `assert`, `fixed`, ... only wrap what follows them,
    // so they end wherever the expression they wrap ends.
    | Expr.Lazy node -> isOpenEndedExpression node.Expr
    | Expr.Single node -> isOpenEndedExpression node.Expr
    // An assignment ends where the value it assigns ends.
    | Expr.Set node -> isOpenEndedExpression node.Set
    | Expr.LongIdentSet node -> isOpenEndedExpression node.Expr
    | Expr.DotIndexedSet node -> isOpenEndedExpression node.Value
    | Expr.NamedIndexedPropertySet node -> isOpenEndedExpression node.Value
    | Expr.DotNamedIndexedPropertySet node -> isOpenEndedExpression node.Set
    | Expr.InfixApp node -> isOpenEndedExpression node.RightHandSide
    | Expr.SameInfixApps node ->
        match List.tryLast node.SubsequentExpressions with
        | Some(_, rhs) -> isOpenEndedExpression rhs
        | None -> isOpenEndedExpression node.LeadingExpr
    | Expr.Tuple node ->
        match List.tryLast node.Items with
        | Some(Choice1Of2 lastExpr) -> isOpenEndedExpression lastExpr
        | _ -> false
    | _ -> false

/// Returns true when putting all expressions on a single line would change semantics.
/// The last expression in the list is always safe (nothing follows it to be "swallowed"),
/// so we only check all items except the last.
let requiresMultilineToPreserveSemantics (exprs: Expr list) =
    match exprs with
    | []
    | [ _ ] -> false
    | _ ->
        exprs
        |> List.take (exprs.Length - 1) // skip the last item: it can't swallow anything to its right
        |> List.exists isOpenEndedExpression

// Chain printing helpers

/// A column in a chain's rendered output, counting from the left margin: where one of its
/// lines starts, where a step would land, or the right margin the run has to stay inside.
type ChainColumn = int

/// How wide a single chain step renders, in characters.
type ChainStepWidth = int

/// What one chain step does to the line it lands on, as decided by `balanceNavigationRun`.
[<RequireQualifiedAccess; Struct>]
type ChainStepPlacement =
    /// The step continues the line the step before it ended on.
    | RidesOnCurrentLine
    /// The step opens a fresh line, indented to the run's own column.
    | OpensNewLine

/// Where a call sits in its chain, as far as its parenthesis is concerned.
[<RequireQualifiedAccess; Struct>]
type ChainCallPosition =
    /// The last call of the chain. Nothing follows it, so an argument that no longer fits beside
    /// the member name may take the line below and bring the `(` with it.
    | Last
    /// A call with a step behind it. Its `(` may not leave the member name, because the gap would
    /// change the parse: `a.Foo (x).Bar()` passes `(x).Bar()` to `Foo` rather than calling `Bar`
    /// on the result.
    | BeforeAnotherStep

/// Layout for `(fun params -> body)`. `MultiLineLambdaClosingNewline` decides where the closing
/// `)` lands, exactly as it would for a call with no receiver.
///
/// `position` decides whether the `(` is free to move down with the lambda. The note above the
/// decision below says what it costs when it is not.
let genLambdaParenArg
    (position: ChainCallPosition)
    (parenNode: ExprParenNode)
    (lambdaNode: ExprLambdaNode)
    : Context -> Context
    =
    // The lambda and the `)` behind it. Both layouts below write the `(` themselves and then hand
    // over to this, so where the `)` lands is answered once.
    //
    // The closing parenthesis takes a line of its own when the setting asks for it and the lambda
    // spans several lines, which is the case the setting is about. Asking whether it did, rather
    // than assuming it will, matters once the argument can move down: from its own line the lambda
    // may well fit, and a `)` below a single line would be left dangling.
    //
    // `startColumn` is the column the `(` was written at, so the `)` can be brought back to it,
    // which matters when the body ends at a shallow column (e.g. a verbatim string in column 0),
    // where a `)` left there breaks the offside rule and produces invalid F#. `beforeClosing` runs
    // between the lambda and the `)`, which is where a layout that indented the lambda unindents.
    let genLambdaAndClosingParen (startColumn: int) (beforeClosing: Context -> Context) : Context -> Context =
        leadingExpressionIsMultiline
            (genLambdaWithParen lambdaNode)
            (fun isMultiline ->
                beforeClosing
                +> ifElseCtx
                    (fun ctx ->
                        isMultiline
                        && ctx.Config.MultiLineLambdaClosingNewline
                        && not (isStroustrupStyleExpr ctx.Config lambdaNode.Expr)
                    )
                    sepNlnUnlessLastEventIsNewline
                    (sepNlnWhenWriteBeforeNewlineNotEmpty +> addFixedSpaces startColumn)
                +> genSingleTextNode parenNode.ClosingParen
            )

    // The lambda beside its `(`, wherever that parenthesis has ended up.
    let genParenLambda (ctx: Context) : Context =
        (genSingleTextNode parenNode.OpeningParen
         +> genLambdaAndClosingParen ctx.WriterModel.Indent sepNone)
            ctx

    if parenNode.HasContentBefore then
        // genMultilineParenArg already moved the argument below the member name.
        genParenLambda
    else

    // Move the whole lambda argument onto its own indented line when leaving it where it is
    // would read badly:
    //   * a single parameter that is itself multiline (a record pattern), or
    //   * the opener does not fit. The opener is the parenthesis, `fun`, the parameters and the
    //     arrow: everything that has to be written before the body can start.
    //
    //         items |> List.tryPick (fun (Interface(ty = t; keyword = k)) ->
    //                               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ the opener
    //
    //     When that runs past the margin, the whole argument moves down a level:
    //
    //         items
    //         |> List.tryPick
    //             (fun (Interface(ty = t; keyword = k)) -> body)
    //
    //     The alternative is to leave `(fun` where it is and hang the parameters underneath it.
    //     The F# style guide rejects that, because the column they hang from depends on the
    //     length of the name in front of them:
    //
    //         items
    //         |> List.tryPick (fun
    //                              (Interface(ty = t; keyword = k)) -> body)
    //
    // The same argument for a call that may not let its `(` go: an intermediate call in a chain.
    // Moving the parenthesis down there changes what the code means, since `a.Foo (x).Bar()`
    // passes `(x).Bar()` to `Foo` rather than calling `Bar` on the result. So the `(` stays put
    // and the break happens behind it instead.
    //
    //     .CallsSomething(
    //         fun
    //             (path, key, value) ->
    //             body)
    //
    // The alternative is to leave `(fun` on the line and hang the parameters underneath it, but
    // the column they would hang from is the length of the member name, which is what
    // "Avoid formatting that is sensitive to name length" asks us not to do. Indenting them one
    // level instead, the shape the guide shows for a lambda whose parameters do not fit, is not
    // available here: below a `(` that sits mid-line it breaks the offside rule.
    fun (ctx: Context) ->
        let singleMultilineParameter: bool =
            match lambdaNode.Parameters with
            | [ singleParam ] -> fst (futureNlnCheckMem (genPat singleParam, ctx))
            | _ -> false

        let openerDoesNotFit: bool =
            futureNlnCheck
                (genSingleTextNode parenNode.OpeningParen
                 +> genSingleTextNode lambdaNode.Fun
                 +> sepSpace
                 +> col sepSpace lambdaNode.Parameters genPat
                 +> sepSpace
                 +> genSingleTextNode lambdaNode.Arrow)
                ctx

        if not (singleMultilineParameter || openerDoesNotFit) then
            genParenLambda ctx
        elif position = ChainCallPosition.Last then
            indentSepNlnUnindent genParenLambda ctx
        else

        // A trivia comment at the end of the body has already written the newline the `)` goes on, so
        // the unindent has to reach back to that line:
        //
        //     .Bar(
        //         fun
        //             (a, b) ->
        //             body
        //             // comment
        //     ) // not one level further in
        (genSingleTextNode parenNode.OpeningParen
         +> indent
         +> sepNln
         +> genLambdaAndClosingParen ctx.WriterModel.Indent unindentWithTriviaAwareness)
            ctx

/// Layout for `(function | ... -> ...)`. Identical wherever the call sits in its chain:
/// `MultiLineLambdaClosingNewline` decides whether `function` goes on its own line.
let genMatchLambdaParenArg (parenNode: ExprParenNode) (matchLambdaNode: ExprMatchLambdaNode) : Context -> Context =
    let keepFunctionWithParen: Context -> Context =
        genSingleTextNode parenNode.OpeningParen
        +> (genSingleTextNode matchLambdaNode.Function
            +> indentSepNlnUnindent (genClauses matchLambdaNode.Clauses)
            |> genNode matchLambdaNode)
        +> sepNlnWhenWriteBeforeNewlineNotEmpty
        +> genSingleTextNode parenNode.ClosingParen

    let breakAfterParen: Context -> Context =
        genSingleTextNode parenNode.OpeningParen
        +> indentSepNlnUnindent (
            genSingleTextNode matchLambdaNode.Function
            +> sepNln
            +> genClauses matchLambdaNode.Clauses
            |> genNode matchLambdaNode
        )
        +> sepNlnUnlessLastEventIsNewline
        +> genSingleTextNode parenNode.ClosingParen

    // Where the call sits in its chain has no say here: a match lambda is laid out the same way as
    // a `fun` lambda, whether its call is the last step or the first. Neither has the line the
    // author happened to start `function` on: the same call written two ways is one call, and
    // formatting both has to land on the same answer.
    ifElseCtx (fun ctx -> ctx.Config.MultiLineLambdaClosingNewline) breakAfterParen keepFunctionWithParen

/// Multiline layout of a call's parenthesised argument `( ... )`, shared by intermediate calls
/// (genSegment) and the terminal call (genTerminal). Everything between `(` and `)` is laid out by
/// the ordinary argument rules; the chain only decides whether the call itself has to move down.
///
/// `position` is the one thing it does decide. An intermediate call may not let go of its `(`,
/// because the gap would change the parse; the terminal call is free to.
let genMultilineParenArg (position: ChainCallPosition) (parenNode: ExprParenNode) : Context -> Context =
    // How the argument breaks, once it is settled where the call starts. Whatever sits between
    // the parentheses is the argument's business, so this is the ordinary layout for one.
    let genByArgumentShape: Context -> Context =
        match parenNode.Expr with
        | Expr.Lambda lambdaNode -> genLambdaParenArg position parenNode lambdaNode |> genNode parenNode
        | Expr.MatchLambda matchLambdaNode -> genMatchLambdaParenArg parenNode matchLambdaNode |> genNode parenNode
        | _ -> genMultilineFunctionApplicationArguments (Expr.Paren parenNode)

    // The argument on its own indented lines, with the closing `)` back at the method's column.
    let genArgumentBelow: Context -> Context =
        genExpr parenNode.Expr
        +> unindentWithTriviaAwareness
        +> sepNlnUnlessLastEventIsNewline
        +> genSingleTextNode parenNode.ClosingParen

    // Trivia attached before the parenthesis or before the argument is decided ahead of the
    // argument's shape, so this is an `if` rather than another match arm. Which of the two nodes
    // carries the trivia is what decides where the `(` may sit.
    if parenNode.HasContentBefore then
        // The trivia sits between the member name and the `(`:
        //
        //     builder.UseUrls
        //         // pick the endpoint
        //         (url)
        //
        // The comment is written first and ends its line, so the `(` cannot follow `UseUrls`
        // and drops to the indented line below.
        //
        // Only the last call of a chain can end up here. An earlier call keeps its `(` glued to
        // the member name, because a gap there changes what the code means: `a.Foo(x).Bar()`
        // calls `Foo` and then `Bar`, while `a.Foo (x).Bar()` passes `(x).Bar()` to `Foo`. A
        // comment makes the same gap a line break would, so a call in the middle of a chain
        // cannot carry one in front of its parenthesis and still be the same program.
        //
        // `genNode` writes the trivia on entering the node, so the indent has to be in place
        // before then. Without it the comment lands back at the receiver's column and the
        // `sepNln` behind it adds a blank line, one more on every format run.
        //
        // Only the position of the call moves. Whether the argument then has to break is asked
        // of a copy of the parenthesis without the trivia, since the comment takes a line of its
        // own either way and would otherwise answer the question by itself.
        let parenWithoutTrivia: Expr =
            mkExprParenNode parenNode.OpeningParen parenNode.Expr parenNode.ClosingParen parenNode.Range

        indent
        +> sepNln
        +> ifElseCtx (futureNlnCheck (genExpr parenWithoutTrivia)) genByArgumentShape (genExpr (Expr.Paren parenNode))
        +> unindent
    elif (Expr.Node parenNode.Expr).HasContentBefore then
        // The trivia sits between the `(` and the argument:
        //
        //     builder.UseUrls(
        //         // the public endpoint
        //         url
        //     )
        //
        // It is written after the parenthesis, which leaves the parenthesis free to stay with
        // the method name. Only the argument moves down, and it does so wherever the call sits
        // in the chain, so an intermediate call is laid out no differently from a terminal one.
        genSingleTextNode parenNode.OpeningParen +> indent +> sepNln +> genArgumentBelow
        |> genNode parenNode
    else
        genByArgumentShape

let genSegment (segment: ChainSegment) : Context -> Context =
    match segment with
    | ChainSegment.DotMember(dot, expr) -> genSingleTextNode dot +> genExpr expr
    | ChainSegment.DotApplication(dot, expr, call) ->
        genSingleTextNode dot
        +> genExpr expr
        +> match call with
           | ChainCall.Unit u -> genUnit u
           | ChainCall.Paren parenNode ->
               // Intermediate paren calls are always tight: any gap would change the parse tree,
               // whether it is a space or a line break.
               expressionFitsOnRestOfLine
                   (genExpr (Expr.Paren parenNode))
                   (genMultilineParenArg ChainCallPosition.BeforeAnotherStep parenNode)
    | ChainSegment.DotIndex(dot, index) ->
        // DotIndex (.[i]) is structurally like DotMember with no call: the dot is explicit
        // for trivia, but the [ ] brackets are not part of the index expression and must
        // be added here rather than delegated to genExpr.
        genSingleTextNode dot +> sepOpenLFixed +> genExpr index +> sepCloseLFixed

/// The opener of a step: the part that has to fit on the line before the step's arguments get
/// any say. For navigation that is the whole step (`.Name`); for a call it stops at the `(`,
/// because what sits between the parentheses is the argument's business, not the chain's.
let genSegmentOpener (segment: ChainSegment) : Context -> Context =
    match segment with
    | ChainSegment.DotApplication(dot, expr, call) ->
        genSingleTextNode dot
        +> genExpr expr
        +> match call with
           | ChainCall.Unit u -> genUnit u
           | ChainCall.Paren parenNode -> genSingleTextNode parenNode.OpeningParen
    | ChainSegment.DotMember _
    | ChainSegment.DotIndex _ -> genSegment segment

/// A name with no dotted content of its own: the shape the head of a chain and a `DotMember`
/// step both take when nothing is happening beyond navigation.
///
/// A type parameter counts too, since `'T` is a name like any other. A constant does not: `"yow"`
/// and `3L` are values, and the rule asks for a name. Neither does a receiver that is bracketed
/// rather than written out, such as `(f x)`, `[ 1; 2 ]` or `{| X = 1 |}`; those are answered by
/// the wildcard below.
let isPlainName (expr: Expr) : bool =
    match expr with
    | Expr.Ident _
    | Expr.Typar _ -> true
    | Expr.OptVar node ->
        match node.Identifier.Content with
        | [ IdentifierOrDot.Ident _ ] -> true
        | _ -> false
    | _ -> false

/// Whether the whole thing being called is a plain dotted name, which is what the space before
/// the terminal call's `(` depends on. A call, an index, a receiver that is not a name, or a type
/// application anywhere in it answers no.
///
/// A type application does not have to be excluded here. One on the called member lifts the call
/// out of the chain, so it arrives at `sepSpaceBeforeParenInFuncInvocation` instead, which is
/// where that half of the rule is answered. It only stays in the chain when something else in the
/// chain is a call or an index, and either of those already answers no on its own.
let isCalledOnPlainDottedName (node: ExprChain) : bool =
    isPlainName node.Head
    && node.Segments
       |> List.forall (fun segment ->
           match segment with
           | ChainSegment.DotApplication _
           | ChainSegment.DotIndex _ -> false
           | ChainSegment.DotMember(_, expr) -> isPlainName expr
       )

/// The space a setting may ask for between the last member name and the terminal call's `(`.
/// Only the final call of a chain is eligible, and only when the chain is a plain dotted name;
/// see the note on tightness in `Chains.md`.
let genTerminalSpace (node: ExprChain) (call: ChainCall) : Context -> Context =
    match node.Terminal with
    | ChainTerminal.NoSpaceAllowed _ -> sepNone
    | ChainTerminal.NoTerminal -> sepNone
    | ChainTerminal.SpaceAllowed _ when not (isCalledOnPlainDottedName node) -> sepNone
    | ChainTerminal.SpaceAllowed _ ->

    match List.tryLast node.Segments with
    | Some(ChainSegment.DotMember(_, funcExpr)) ->
        match call with
        | ChainCall.Unit u -> sepSpaceBeforeParenInFuncInvocation funcExpr (Expr.Constant(Constant.Unit u))
        | ChainCall.Paren parenNode -> sepSpaceBeforeParenInFuncInvocation funcExpr (Expr.Paren parenNode)
    | _ -> sepNone

/// The opener of the terminal call — the `(` and any space in front of it. This is the least
/// the navigation before it has to leave room for.
let genTerminalOpener (node: ExprChain) : Context -> Context =
    match node.Terminal with
    | ChainTerminal.NoTerminal -> sepNone
    | ChainTerminal.SpaceAllowed call
    | ChainTerminal.NoSpaceAllowed call ->

    genTerminalSpace node call
    +> match call with
       | ChainCall.Unit u -> genUnit u
       | ChainCall.Paren parenNode -> genSingleTextNode parenNode.OpeningParen

/// A whole step on one line: navigation, or a call with its arguments. Used to ask whether a
/// wrap exists that would leave the call intact, so its arguments never have to break. This
/// deliberately renders the one-line form rather than asking whether it fits *here*, because
/// where "here" is, is exactly what the wrap is about to decide.
let genSegmentOnOneLine (segment: ChainSegment) : Context -> Context =
    match segment with
    | ChainSegment.DotApplication(dot, expr, call) ->
        genSingleTextNode dot
        +> genExpr expr
        +> match call with
           | ChainCall.Unit u -> genUnit u
           | ChainCall.Paren parenNode -> genExpr (Expr.Paren parenNode)
    | ChainSegment.DotMember _
    | ChainSegment.DotIndex _ -> genSegment segment

/// The terminal call on one line, arguments included. The counterpart of `genTerminalOpener`.
let genTerminalOnOneLine (node: ExprChain) : Context -> Context =
    match node.Terminal with
    | ChainTerminal.NoTerminal -> sepNone
    | ChainTerminal.SpaceAllowed call
    | ChainTerminal.NoSpaceAllowed call ->

    genTerminalSpace node call
    +> match call with
       | ChainCall.Unit u -> genUnit u
       | ChainCall.Paren parenNode -> genExpr (Expr.Paren parenNode)

let genTerminal (node: ExprChain) : Context -> Context =
    match node.Terminal with
    | ChainTerminal.NoTerminal -> sepNone
    | ChainTerminal.SpaceAllowed call
    | ChainTerminal.NoSpaceAllowed call ->

    let addSpace: Context -> Context = genTerminalSpace node call

    match call with
    | ChainCall.Unit u -> addSpace +> genUnit u
    | ChainCall.Paren parenNode ->

    let short: Context -> Context = addSpace +> genExpr (Expr.Paren parenNode)

    let long: Context -> Context =
        addSpace +> genMultilineParenArg ChainCallPosition.Last parenNode

    expressionFitsOnRestOfLine short long

/// Decide where a run of navigation steps breaks when it does not fit on one line.
///
/// `widths` holds the rendered width of each step, in order. The run starts at column
/// `startColumn`, every line after the first starts at `indentColumn`, and no line should pass
/// `maxColumn`. The result says, for each step, whether it opens a fresh line.
///
/// Filling greedily — take steps until the margin is reached, then break — leaves one line
/// packed to the margin with a short remnant behind it. Instead we look for the narrowest
/// margin that still fits the run in the same number of lines, and fill greedily against
/// *that*. Squeezing the margin evens the lines out, it can never cost an extra line, and
/// because the fill underneath is still greedy the earlier lines stay the longer ones.
let balanceNavigationRun
    (startColumn: ChainColumn)
    (indentColumn: ChainColumn)
    (maxColumn: ChainColumn)
    (widths: ChainStepWidth list)
    : ChainStepPlacement list
    =
    // One placement per step, threading the column the next step would start at: a step that
    // still fits rides on the current line, one that does not opens a fresh line at the run's
    // indent.
    let fillAt (margin: ChainColumn) : ChainStepPlacement list =
        let placeNextStep (column: ChainColumn) (width: ChainStepWidth) : ChainStepPlacement * ChainColumn =
            if column + width <= margin then
                ChainStepPlacement.RidesOnCurrentLine, column + width
            else
                ChainStepPlacement.OpensNewLine, indentColumn + width

        List.mapFold placeNextStep startColumn widths |> fst

    let lineCount (placements: ChainStepPlacement list) : int =
        let opensLine (placement: ChainStepPlacement) : bool =
            placement = ChainStepPlacement.OpensNewLine

        1 + List.length (List.filter opensLine placements)

    // The fewest lines this run can take: whatever the real margin already achieves.
    let fewestLines: int = lineCount (fillAt maxColumn)

    // Narrow the margin as far as it will go without buying an extra line. A run only ever
    // needs more lines as the margin shrinks, so a binary search finds the narrowest one.
    let rec narrowest (low: ChainColumn) (high: ChainColumn) : ChainColumn =
        if low >= high then
            high
        else

        let middle: ChainColumn = (low + high) / 2

        if lineCount (fillAt middle) <= fewestLines then
            narrowest low middle
        else
            narrowest (middle + 1) high

    fillAt (narrowest 0 maxColumn)

let genChain (node: ExprChain) : Context -> Context =
    // The receiver, every navigation step and the method name are rendered together in
    // source order with no line breaks between them; only the terminal call's arguments may
    // wrap (`genTerminal` breaks them like an ordinary `f(args)`). This same rendering
    // doubles as the "does the whole chain fit on one line?" candidate — when it fits, it
    // *is* the one-liner. (`Chains.md` calls this layout "keeping the chain together".)
    let genChainKeptTogether: Context -> Context =
        genExpr node.Head +> col sepNone node.Segments genSegment +> genTerminal node

    // A segment is HEAVY — it earns its own line in a pipeline — when it is an
    // intermediate call (`.Foo(x)`), or a member / index whose bracket payload is
    // large enough to render on multiple lines (a long `.Cast<..>`, a big `.[expr]`).
    // Everything else is light NAVIGATION (`.Name`, a short `.[0]`) and rides at the
    // front of the next line instead of taking one of its own.
    let isHeavy (segment: ChainSegment) (ctx: Context) : bool =
        // Heavy only when the member's own bracket payload renders on multiple lines.
        // We probe the payload alone (not the whole segment) so a comment attached to a
        // plain `.Name` does not masquerade as a multiline type application, and so mere
        // right-margin overflow does not count either.
        let payloadIsMultiline (payload: Context -> Context) = fst (futureNlnCheckMem (payload, ctx))

        match segment with
        | ChainSegment.DotApplication _ -> true
        | ChainSegment.DotMember(_, expr) ->
            match expr with
            | Expr.TypeApp _ -> payloadIsMultiline (genExpr expr)
            | _ -> false
        | ChainSegment.DotIndex(_, index) -> payloadIsMultiline (genExpr index)

    // A `#if`/`#else` directive before a segment's dot pins that segment to its own line.
    // Directly after the receiver this makes the navigation split from the call it would
    // otherwise lead; deeper in the chain the segment already starts a fresh line, so the
    // directive changes nothing and the following call still rides with it.
    let segmentBeginsWithDirective (segment: ChainSegment) : bool =
        let dot =
            match segment with
            | ChainSegment.DotMember(dot, _)
            | ChainSegment.DotApplication(dot, _, _)
            | ChainSegment.DotIndex(dot, _) -> dot

        dot.ContentBefore
        |> Seq.exists (fun trivia ->
            match trivia.Content with
            | TriviaContent.Directive _ -> true
            | _ -> false
        )

    let terminalIsCall: bool =
        match node.Terminal with
        | ChainTerminal.SpaceAllowed _
        | ChainTerminal.NoSpaceAllowed _ -> true
        | ChainTerminal.NoTerminal -> false

    // Is the receiver a plain value, a bare identifier like `config`, `this` or the
    // dot-lambda `_`? A dotted path never lands here: every dot became a segment, so the
    // head of `config.Settings.GetValue(x)` is just `config`. Only a plain value may share
    // its line with the navigation and method name of a single trailing call. A compound
    // receiver (a call `Mock()`, a parenthesised expression `(x :> T)`, a generic
    // `Animal<Id>`) is not eligible to be kept together and leads a pipeline instead.
    let headIsSimple: bool =
        match node.Head with
        | Expr.Ident _
        | Expr.OptVar _ -> true
        | _ -> false

    // Leading-dot pipeline: two or more actions, a chain that ends in navigation, a
    // compound receiver, or a head plus navigation that does not fit on one line (see
    // the branch on `headAndSegmentsFit` below). Walk the segments and place each one:
    //   * every ACTION starts its own line, led by its dot;
    //   * light NAVIGATION rides at the front of the line of the action it
    //     introduces — or, directly after the receiver, on the receiver's line;
    //   * a run of navigation too long for one line is balanced across several
    //     (see `balanceNavigationRun`).
    let genLeadingDotPipeline (ctx: Context) : Context =
        // Width of a fragment as it would render right here. A fragment that takes lines of
        // its own — a comment on the dot forces that — adds nothing to the line the run is
        // filling, so it contributes no width rather than a meaningless one.
        let widthOf (fragment: Context -> Context) (ctx: Context) : ChainStepWidth =
            if fst (futureNlnCheckMem (fragment, ctx)) then
                0
            else
                ctx.WithDummy(fragment).Column - ctx.Column

        // Does this segment claim a line of its own? Actions always do, and so does a
        // segment whose dot carries an `#if` directive while we are still on the
        // receiver's line: that splits the navigation from the call it would lead.
        let claimsOwnLine (onHeadLine: bool) (segment: ChainSegment) (ctx: Context) : bool =
            isHeavy segment ctx || (onHeadLine && segmentBeginsWithDirective segment)

        // A step whose dot carries a comment renders on more than one line all by itself, so
        // it has no width to balance and cannot share a line with what came before. It opens
        // one instead, and the steps after it are measured afresh from where it left off.
        let rendersOnItsOwnLines (segment: ChainSegment) (ctx: Context) : bool =
            fst (futureNlnCheckMem (genSegment segment, ctx))

        // Open a fresh line for a step. The step that leaves the receiver's line is also the one
        // that establishes the pipeline's indent, hence the flag. Both forms are trivia aware: a
        // comment already ended the line it sits on, so a second newline would open a blank one,
        // and every further pass would open another.
        let openLine (establishIndent: bool) : Context -> Context =
            if establishIndent then
                indentSepNlnWithTriviaAwareness
            else
                sepNlnUnlessLastEventIsNewline

        // Emit one navigation step, either on the current line or opening a fresh one.
        let placeStep (onHeadLine: bool) (placement: ChainStepPlacement) (segment: ChainSegment) : Context -> Context =
            match placement with
            | ChainStepPlacement.OpensNewLine -> openLine onHeadLine +> genSegment segment
            | ChainStepPlacement.RidesOnCurrentLine -> genSegment segment

        // Walk a run of navigation whose placements have already been decided, reporting
        // back whether the receiver's line is still the current one.
        let rec placeRun
            (onHeadLine: bool)
            (steps: (ChainSegment * ChainStepPlacement) list)
            (ctx: Context)
            : bool * Context
            =
            match steps with
            | [] -> onHeadLine, ctx
            | (segment, placement) :: rest ->

            let stillOnHeadLine: bool =
                match placement with
                | ChainStepPlacement.OpensNewLine -> false
                | ChainStepPlacement.RidesOnCurrentLine -> onHeadLine

            placeRun stillOnHeadLine rest (placeStep onHeadLine placement segment ctx)

        // onHeadLine — still on the receiver's line; no break has been emitted
        //              yet, so the first break must also `indent`.
        // mustBreak  — the previous segment was an action, so whatever comes
        //              next has to start on a fresh line.
        let rec place (onHeadLine: bool) (mustBreak: bool) (segments: ChainSegment list) (ctx: Context) : Context =
            match segments with
            | [] -> (genTerminal node +> onlyIfNot onHeadLine unindent) ctx
            | segment :: rest when claimsOwnLine onHeadLine segment ctx ->
                // An action starts a new line when it opens the pipeline
                // (leaving the receiver's line) or follows another action;
                // otherwise it rides after the navigation that introduced it.
                let placeAction: Context -> Context =
                    if onHeadLine then openLine true +> genSegment segment
                    elif mustBreak then openLine false +> genSegment segment
                    else genSegment segment

                place false true rest (placeAction ctx)
            | segment :: rest when rendersOnItsOwnLines segment ctx ->
                place false false rest ((openLine onHeadLine +> genSegment segment) ctx)
            | _ ->
                // A run of navigation, taken as a whole so its breaks can be balanced. It stops
                // at anything that cannot share a line, so every step in it has a real width.
                let run, afterRun =
                    segments
                    |> List.partitionWhile (fun _ segment ->
                        not (claimsOwnLine onHeadLine segment ctx)
                        && not (rendersOnItsOwnLines segment ctx)
                    )

                // Where a fresh line would start, and where this run starts.
                let indentColumn: ChainColumn =
                    ctx.WithDummy(onlyIf onHeadLine indent +> sepNln).Column

                let startColumn: ChainColumn = if mustBreak then indentColumn else ctx.Column

                let maxColumn: ChainColumn = ctx.Config.MaxLineLength

                let decidePlacements (widths: ChainStepWidth list) : ChainStepPlacement list =
                    // A run that follows an action always opens a fresh line. The balance below
                    // already measured from that line's indent, so only the placement of the
                    // first step needs correcting.
                    let balanced: ChainStepPlacement list =
                        match balanceNavigationRun startColumn indentColumn maxColumn widths with
                        | _ :: rest when mustBreak -> ChainStepPlacement.OpensNewLine :: rest
                        | placements -> placements

                    // The receiver is not a step, so a line holding nothing but the receiver has
                    // nothing on it to balance — it is a wasted line, not a short one. Whenever
                    // the receiver's line can hold the first step, it keeps it, and the rest of
                    // the run is balanced from there.
                    match balanced, widths with
                    | ChainStepPlacement.OpensNewLine :: _, firstWidth :: laterWidths when
                        not mustBreak && startColumn + firstWidth <= maxColumn
                        ->
                        ChainStepPlacement.RidesOnCurrentLine
                        :: balanceNavigationRun (startColumn + firstWidth) indentColumn maxColumn laterWidths
                    | _ -> balanced

                // The steps on their own, carrying nothing for what comes after them.
                let stepWidths: ChainStepWidth list =
                    run |> List.map (fun segment -> widthOf (genSegment segment) ctx)

                let plainPlacements: ChainStepPlacement list = decidePlacements stepWidths

                // Does the run really share its last line with what follows it? The terminal
                // call always rides there. An intermediate action does too — unless the run
                // never left the receiver's line, because an action leaving that line claims
                // one of its own and the run has nothing to make room for.
                let sharesItsLastLine: bool =
                    List.isEmpty afterRun
                    || not onHeadLine
                    || List.contains ChainStepPlacement.OpensNewLine plainPlacements

                let placements: ChainStepPlacement list =
                    if not sharesItsLastLine then
                        plainPlacements
                    else

                    // Nothing after the run means the chain's terminal call rides there.
                    let opener, whole =
                        match afterRun with
                        | [] -> genTerminalOpener node, genTerminalOnOneLine node
                        | action :: _ -> genSegmentOpener action, genSegmentOnOneLine action

                    // Charge the run's final step for `part` of the call that rides after it.
                    let charge (part: Context -> Context) : ChainStepWidth list =
                        let lastStep: int = List.length run - 1
                        let callWidth: ChainStepWidth = widthOf part ctx

                        stepWidths
                        |> List.mapi (fun i width -> if i = lastStep then width + callWidth else width)

                    // Wrapping the navigation to make room for the arguments beats breaking
                    // the arguments, so the call is charged whole whenever a line of the run
                    // could hold it. When none can — the arguments are too wide however the
                    // navigation wraps — only the opener has to fit and the arguments break
                    // as usual.
                    let chargingWhole: ChainStepWidth list = charge whole

                    let wholeCallFitsOnALine: bool =
                        not (fst (futureNlnCheckMem (whole, ctx)))
                        && chargingWhole |> List.forall (fun width -> indentColumn + width <= maxColumn)

                    decidePlacements (
                        if wholeCallFitsOnALine then
                            chargingWhole
                        else
                            charge opener
                    )

                let onHeadLine, ctx = placeRun onHeadLine (List.zip run placements) ctx
                place onHeadLine false afterRun ctx

        // Indexing a parenthesised value — `(expr).[0]` — is a plain access, not a
        // pipeline: the index rides tight onto the closing paren instead of breaking.
        let isParenThenIndex: bool =
            (match node.Head with
             | Expr.Paren _ -> true
             | _ -> false)
            && (
                match node.Segments with
                | [ ChainSegment.DotIndex _ ] -> true
                | _ -> false
            )
            && not terminalIsCall

        // A comment after the receiver ends its line whatever the rest of the chain wanted, so
        // the navigation behind it cannot ride along. Where the comment is attached depends on
        // how it was written: a trailing `config // note` lands on the receiver's own node,
        // while one written on the line below lands on the last identifier inside it. Both
        // print the same way, so both have to be found, or the steps after the comment resume
        // at the receiver's own indent and the result no longer parses.
        let rec endsWithComment (n: Node) : bool =
            n.HasContentAfter
            || (
                match Array.tryLast n.Children with
                | Some last -> endsWithComment last
                | None -> false
            )

        // Otherwise the first segment starts a fresh line when the receiver is compound
        // (it leads a pipeline).
        let receiverForcesBreak: bool =
            endsWithComment (Expr.Node node.Head)
            || (not headIsSimple && not isParenThenIndex)

        place true receiverForcesBreak node.Segments (genExpr node.Head ctx)

    // Chosen when the whole chain does not fit on one line: either keep the chain together
    // (and let the terminal's arguments wrap) or fall back to the leading-dot pipeline.
    let long (ctx: Context) : Context =
        // Keeping the chain together is only allowed for a single call at the very end:
        // every segment is light navigation and the terminal is the one and only action.
        let everySegmentIsLight: bool =
            node.Segments |> List.forall (fun segment -> not (isHeavy segment ctx))

        // Keeping the chain together holds the receiver, navigation and method name on one
        // line. It gives way to the leading-dot pipeline when a comment between the steps
        // forces a break, or when breaking actually *helps* the width. With several segments,
        // spreading them across lines always helps. With a single method, breaking only helps
        // when that method would fit on its own line — if the method itself is the overflow (a
        // very long name), there is nothing to gain, so it stays together and the arguments wrap.
        //
        // Hence the two arms below ask genuinely different questions, and it is worth being
        // explicit about why:
        //   * ONE segment  — `receiver.Method(args)`. The pipeline has exactly one line to
        //     offer (`.Method(args)` under the receiver), so it is only an improvement if
        //     `.Method` actually fits there. `methodOverflowsOnItsOwn` asks that. When the
        //     method name alone already overruns the margin, moving it down changes nothing
        //     and we would have traded a readable `receiver.Method(` opener for a lone dotted
        //     line that still overflows.
        //   * MANY segments — the pipeline can spread the segments over several lines, so it
        //     always reduces width. There is no "would it even help?" question to ask; we only
        //     need to know whether the combined head + segments overflow in the first place.
        let headAndSegmentsFit: bool =
            match node.Segments with
            | [ single ] ->
                let combinedForcesBreak: bool =
                    futureNlnCheck (genExpr node.Head +> genSegment single) ctx

                let methodOverflowsOnItsOwn: bool = snd (futureNlnCheckMem (genSegment single, ctx))
                not (combinedForcesBreak && not methodOverflowsOnItsOwn)
            | _ -> not (futureNlnCheck (genExpr node.Head +> col sepNone node.Segments genSegment) ctx)

        if terminalIsCall && everySegmentIsLight && headIsSimple && headAndSegmentsFit then
            genChainKeptTogether ctx
        else

        // Put the dots of the chain further right than where the chain started:
        //
        //     |> (someObject
        //             .First(one)
        //             .Second(two))
        //
        // A dot level with the head, or left of it, reads as a new item rather than as the
        // chain continuing. Inside a parenthesis the parser agrees and refuses the output.
        // Nothing is written yet, so `ctx.Column` is the column the head will start on.
        indentPast ctx.Column genLeadingDotPipeline ctx

    // Try the whole chain on one line first; otherwise `long` decides between keeping the
    // chain together (with wrapped arguments) and the leading-dot pipeline.
    expressionFitsOnRestOfLine genChainKeptTogether long

let genExpr (e: Expr) =
    match e with
    | Expr.Lazy node ->
        let genInfixExpr (ctx: Context) =
            isShortExpression
                ctx.Config.MaxInfixOperatorExpression
                // if this fits on the rest of line right after the lazy keyword, it should be wrapped in parenthesis.
                (genExpr (wrapInParentheses node.Expr))
                // if it is multiline there is no need for parenthesis, because of the indentation
                (indent +> sepNln +> genExpr node.Expr +> unindent)
                ctx

        let genNonInfixExpr =
            autoIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.Expr)

        genSingleTextNode node.LazyWord
        +> sepSpaceUnlessWriteBeforeNewlineNotEmpty
        +> ifElse node.ExprIsInfix genInfixExpr genNonInfixExpr
        |> genNode node
    | Expr.Single node ->
        genSingleTextNode node.Leading
        +> onlyIf node.AddSpace sepSpaceUnlessWriteBeforeNewlineNotEmpty
        +> ifElse
            node.SupportsStroustrup
            (autoIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup genExpr node.Expr)
            (autoIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.Expr))
        |> genNode node
    | Expr.Constant node -> genConstant node
    | Expr.Null node -> genSingleTextNode node
    | Expr.Quote node -> genQuoteExpr node
    | Expr.Typed node ->
        let short =
            let genOperator ctx =
                if node.Operator.Length > 1 || ctx.Config.SpaceBeforeColon then
                    (sepSpace +> !-node.Operator) ctx
                else
                    !- node.Operator ctx

            genExpr node.Expr +> genOperator +> sepSpace +> genType node.Type

        let long =
            let genOperatorAndType: Context -> Context =
                !-node.Operator
                +> sepSpace
                +> if startsWithTuple node.Type then
                       // someValue
                       // :> (int *
                       //     Long)    one level in: a tuple puts its lines at the indent, the
                       //              column of `:>`
                       indent +> genType node.Type +> unindent
                   else
                       genType node.Type

            if node.Operator = ":?" then
                // someValue
                //     :? LongTypeName    one level in: `:?` is no infix operator, so on the column
                //                        of `someValue` it starts a new expression
                genExpr node.Expr +> indentSepNlnUnindent genOperatorAndType
            else
                genExpr node.Expr +> sepNln +> genOperatorAndType

        match node.Expr with
        | Expr.Lambda _ -> long
        | _ -> expressionFitsOnRestOfLine short long
        |> genNode node
    | Expr.New node ->
        match node.Arguments with
        | ParenExpr _ ->
            let sepSpaceBeforeArgs (ctx: Context) =
                match node.Type with
                | UppercaseType -> onlyIf ctx.Config.SpaceBeforeUppercaseInvocation sepSpace ctx
                | LowercaseType -> onlyIf ctx.Config.SpaceBeforeLowercaseInvocation sepSpace ctx

            let short =
                genSingleTextNode node.NewKeyword
                +> sepSpace
                +> genType node.Type
                +> sepSpaceBeforeArgs
                +> genExpr node.Arguments

            let long =
                genSingleTextNode node.NewKeyword
                +> sepSpace
                +> genType node.Type
                +> sepSpaceBeforeArgs
                +> genMultilineFunctionApplicationArguments node.Arguments

            expressionFitsOnRestOfLine short long
        | _ ->
            genSingleTextNode node.NewKeyword
            +> sepSpace
            +> genType node.Type
            +> sepSpace
            +> genExpr node.Arguments
        |> genNode node
    | Expr.Tuple node -> genTupleExpr node
    | Expr.StructTuple node ->
        genSingleTextNode node.Struct
        +> sepSpace
        +> sepOpenT
        +> genTupleExpr node.Tuple
        +> genSingleTextNode node.ClosingParen
        |> genNode node
    | Expr.ArrayOrList node -> fun ctx -> genArrayOrList (ctx.Config.MultilineBracketStyle = Cramped) node ctx
    | Expr.Record node ->
        let smallRecordExpr = genSmallRecordNode node
        let multilineRecordExpr: Context -> Context = genMultilineRecord false node
        genRecordExpression smallRecordExpr multilineRecordExpr node
    | Expr.AnonStructRecord node ->
        let genStructPrefix = genSingleTextNodeWithSpaceSuffix sepSpace node.Struct
        let smallRecordExpr = genStructPrefix +> genSmallRecordNode node

        let hasTriviaAfterStruct: bool = node.Struct.HasContentAfter

        // On the line of `struct`, a copy expression sits too far to the right for fields that go one level in:
        // struct {| source with
        //     A = 1 // offside of `source`
        // |}
        let genRecord: Context -> Context =
            genMultilineRecord (not hasTriviaAfterStruct) node

        let multilineRecordExpr: Context -> Context =
            genStructPrefix
            +> ifElse hasTriviaAfterStruct (indentSepNlnUnindent genRecord) genRecord

        genRecordExpression smallRecordExpr multilineRecordExpr node
    | Expr.InheritRecord node ->
        let genSmallInheritRecordExpr =
            genSmallRecordBaseExpr
                ((genSingleTextNode node.InheritConstructor.InheritKeyword
                  +> sepSpace
                  +> genInheritConstructor node.InheritConstructor
                  |> genNode (InheritConstructor.Node node.InheritConstructor))
                 +> onlyIf node.HasItems sepSemi)
                node

        let genMultilineInheritRecordExpr =
            let fieldsExpr genRecordField =
                genMultilineRecordFieldsExpr genRecordField node

            let genInheritInfo =
                (genSingleTextNode node.InheritConstructor.InheritKeyword
                 +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genInheritConstructor node.InheritConstructor)
                 |> genNode (InheritConstructor.Node node.InheritConstructor))
                +> onlyIf node.HasItems sepNln

            let genMultilineAlignBrackets =
                genSingleTextNode node.OpeningBrace
                +> indentSepNlnUnindent (genInheritInfo +> fieldsExpr genRecordFieldNameAligned)
                +> sepNlnUnlessLastEventIsNewline
                +> genSingleTextNode node.ClosingBrace

            let genMultilineCramped (ctx: Context) =
                // This is the column each field should start on.
                let targetColumn =
                    let openBraceLength = node.OpeningBrace.Text.Length

                    ctx.Column
                    + (if ctx.Config.SpaceAroundDelimiter then
                           openBraceLength + 1
                       else
                           openBraceLength)

                (genSingleTextNodeSuffixDelimiter node.OpeningBrace
                 +> atCurrentColumn genInheritInfo
                 +> col
                     sepNln
                     node.Fields
                     (fun e ->
                         // Add spaces to ensure the record field (incl trivia) starts at the right column.
                         addFixedSpaces targetColumn
                         // Potential indentations will be in relation to the opening curly brace.
                         +> genExprRecordFieldOrSpread (genRecordFieldNameCramped false) e
                     )
                 +> addSpaceIfSpaceAroundDelimiter
                 +> genSingleTextNode node.ClosingBrace)
                    ctx

            ifAlignOrStroustrupBrackets genMultilineAlignBrackets genMultilineCramped

        genRecordExpression genSmallInheritRecordExpr genMultilineInheritRecordExpr node
    | Expr.ObjExpr node ->
        let param = optSingle genExpr node.Expr

        if node.Bindings.IsEmpty && node.Members.IsEmpty && node.Interfaces.IsEmpty then
            // See https://devblogs.microsoft.com/dotnet/announcing-f-5/#default-interface-member-consumption
            genSingleTextNode node.OpeningBrace
            +> addSpaceIfSpaceAroundDelimiter
            +> genSingleTextNode node.New
            +> sepSpace
            +> genType node.Type
            +> param
            +> addSpaceIfSpaceAroundDelimiter
            +> genSingleTextNode node.ClosingBrace
        else
            let genInterfaceImpl (node: InterfaceImplNode) =
                if node.Bindings.IsEmpty && node.Members.IsEmpty then
                    genSingleTextNode node.Interface +> sepSpace +> genType node.Type
                else
                    genSingleTextNode node.Interface
                    +> sepSpace
                    +> genType node.Type
                    +> sepSpace
                    +> optSingle genSingleTextNode node.With
                    +> indentSepNlnUnindent (genBindings false node.Bindings +> genMemberDefnList node.Members)
                |> genNode node

            let genBody =
                let sepNlnBeforeInterfaces =
                    match node.Interfaces with
                    | [] -> sepNone
                    | h :: _ -> sepNlnUnlessContentBefore h

                indentSepNlnUnindent (genBindings false node.Bindings +> genMemberDefnList node.Members)
                +> sepNlnBeforeInterfaces
                +> colEx sepNlnUnlessContentBefore node.Interfaces genInterfaceImpl

            let genObjExprCramped: Context -> Context =
                genSingleTextNode node.OpeningBrace
                +> addSpaceIfSpaceAroundDelimiter
                +> atCurrentColumn (
                    genSingleTextNode node.New
                    +> sepSpace
                    +> genType node.Type
                    +> param
                    +> sepSpace
                    +> optSingle genSingleTextNode node.With
                    +> genBody
                )
                +> addSpaceIfSpaceAroundDelimiter
                +> genSingleTextNode node.ClosingBrace

            let genObjExprAlignBrackets: Context -> Context =
                let genObjExpr =
                    atCurrentColumn (
                        genSingleTextNode node.New
                        +> sepSpace
                        +> genType node.Type
                        +> param
                        +> sepSpace
                        +> optSingle genSingleTextNode node.With
                        +> genBody
                    )

                atCurrentColumnIndent (
                    genSingleTextNode node.OpeningBrace
                    +> addSpaceIfSpaceAroundDelimiter
                    +> genObjExpr
                    +> sepNln
                    +> genSingleTextNode node.ClosingBrace
                )

            let genObjExprStroustrup: Context -> Context =
                genSingleTextNode node.OpeningBrace
                +> indentSepNlnUnindent (
                    genSingleTextNode node.New
                    +> sepSpace
                    +> genType node.Type
                    +> param
                    +> sepSpace
                    +> optSingle genSingleTextNode node.With
                    +> genBody
                )
                +> sepNln
                +> genSingleTextNode node.ClosingBrace

            fun ctx ->
                match ctx.Config.MultilineBracketStyle with
                | Stroustrup -> genObjExprStroustrup ctx
                | Aligned -> genObjExprAlignBrackets ctx
                | Cramped -> genObjExprCramped ctx
        |> genNode node
    | Expr.While node ->
        atCurrentColumn (
            genSingleTextNode node.While
            +> sepSpace
            +> genExpr node.WhileExpr
            +> !-" do"
            +> indentSepNlnUnindent (genExpr node.DoExpr)
        )
        |> genNode node
    | Expr.For node ->
        atCurrentColumn (
            genSingleTextNode node.For
            +> sepSpace
            +> genSingleTextNode node.Ident
            +> sepSpace
            +> genSingleTextNode node.Equals
            +> sepSpace
            +> genExpr node.IdentBody
            +> ifElse node.Direction (!-" to ") (!-" downto ")
            +> genExpr node.ToBody
            +> !-" do"
            +> indent
            +> sepNln
            +> genExpr node.DoBody
            +> unindent
        )
        |> genNode node
    | Expr.ForEach node ->
        atCurrentColumn (
            genSingleTextNode node.For
            +> sepSpace
            +> genPat node.Pattern
            +> !-" in "
            +> autoIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.EnumExpr)
            +> ifElse
                node.IsArrow
                (sepArrow +> autoIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.BodyExpr))
                (!-" do" +> indent +> sepNln +> genExpr node.BodyExpr +> unindent)
        )
        |> genNode node
    | Expr.NamedComputation node ->
        let short =
            genExpr node.Name
            +> sepSpace
            +> genSingleTextNode node.OpeningBrace
            +> addSpaceIfSpaceAroundDelimiter
            +> genExpr node.Body
            +> addSpaceIfSpaceAroundDelimiter
            +> genSingleTextNode node.ClosingBrace

        let long =
            genExpr node.Name
            +> sepSpace
            +> genSingleTextNode node.OpeningBrace
            +> indentSepNlnUnindent (genExpr node.Body)
            +> sepNlnUnlessLastEventIsNewline
            +> genSingleTextNode node.ClosingBrace

        expressionFitsOnRestOfLine short long |> genNode node
    | Expr.Computation node ->
        genSingleTextNode node.OpeningBrace
        +> addSpaceIfSpaceAroundDelimiter
        +> genExpr node.Body
        +> addSpaceIfSpaceAroundDelimiter
        +> genSingleTextNode node.ClosingBrace
        |> genNode node
    | Expr.CompExprBody node ->
        let genStatements =
            node.Statements
            |> List.map (
                function
                | ComputationExpressionStatement.BindingStatement bindingNode ->
                    ColMultilineItem(genBinding bindingNode, sepNlnUnlessContentBefore bindingNode)
                | ComputationExpressionStatement.OtherStatement e ->
                    ColMultilineItem(genExpr e, sepNlnUnlessContentBefore (Expr.Node e))
            )
            |> colWithNlnWhenItemIsMultilineUsingConfig
            |> genNode node

        match node.Statements with
        | [ ComputationExpressionStatement.BindingStatement bindingNode
            ComputationExpressionStatement.OtherStatement otherNode ] when bindingNode.In.IsSome ->
            let short: Context -> Context =
                genBinding bindingNode +> sepSpace +> genExpr otherNode |> genNode node

            expressionFitsOnRestOfLine short genStatements
        | _ -> genStatements
    | Expr.JoinIn node ->
        genExpr node.LeftHandSide
        +> sepSpace
        +> genSingleTextNode node.In
        +> sepSpace
        +> atCurrentColumn (genExpr node.RightHandSide)
        |> genNode node
    | Expr.ParenLambda node ->
        genSingleTextNode node.OpeningParen
        +> leadingExpressionIsMultiline
            (genLambdaWithParen node.Lambda +> sepNlnWhenWriteBeforeNewlineNotEmpty)
            (fun isMultiline ctx ->
                onlyIf
                    (isMultiline
                     && ctx.Config.MultiLineLambdaClosingNewline
                     && not (isStroustrupStyleExpr ctx.Config node.Lambda.Expr))
                    sepNlnUnlessLastEventIsNewline
                    ctx
            )
        +> genSingleTextNode node.ClosingParen
        |> genNode node
    | Expr.Lambda node -> genLambda node
    | Expr.MatchLambda node ->
        genSingleTextNode node.Function +> sepNln +> genClauses node.Clauses
        |> genNode node
    | Expr.Match node ->
        atCurrentColumn (
            genControlExpressionStart
                (enterNode node.Match)
                (genSingleTextNodeText node.Match +> leaveNode node.Match)
                (genExpr node.MatchExpr)
                node.With
            +> sepNln
            +> genClauses node.Clauses
        )
        |> genNode node
    | Expr.TraitCall node ->
        genType node.Type
        +> sepColon
        +> sepOpenT
        +> genMemberDefn node.MemberDefn
        +> sepCloseT
        +> sepSpace
        +> genExpr node.Expr
        |> genNode node
    | Expr.ParenILEmbedded node -> genSingleTextNode node
    | Expr.ParenFunctionNameWithStar node ->
        genSingleTextNode node.OpeningParen
        +> sepSpace
        +> genSingleTextNode node.FunctionName
        +> sepSpace
        +> genSingleTextNode node.ClosingParen
        |> genNode node
    | Expr.Paren node ->
        match node.Expr with
        | Expr.CompExprBody _ ->
            genSingleTextNode node.OpeningParen
            +> atCurrentColumn (genExpr node.Expr)
            +> genSingleTextNode node.ClosingParen
        | _ ->
            genSingleTextNode node.OpeningParen
            +> sepNlnWhenWriteBeforeNewlineNotEmpty
            +> genExpr node.Expr
            +> genSingleTextNode node.ClosingParen
        |> genNode node
    | Expr.Dynamic node ->
        // Chain expressions that serve as the function expression (e.g. Jest.expect(json)) are
        // already printed tight — no space before their terminal paren — so genExpr is sufficient.
        // See #3135.
        genExpr node.FuncExpr +> !-"?" +> genExpr node.ArgExpr |> genNode node
    | Expr.DynamicChain node ->
        // A chain of `?` accesses is printed tight (no space before paren args).
        // Adding a space changes the parsing of the next `?member`. See #3159.
        let genItem (item: ExprDynamicChainItemNode) =
            !-"?"
            +> genExpr item.MemberExpr
            +> (
                match item.ParenArg with
                | Some arg -> genExpr arg
                | None -> sepNone
            )
            |> genNode item

        genExpr node.LeadingExpr +> col sepNone node.Items genItem |> genNode node
    | Expr.PrefixApp node ->
        let genWithoutSpace = genSingleTextNode node.Operator +> genExpr node.Expr
        let genWithSpace = genSingleTextNode node.Operator +> sepSpace +> genExpr node.Expr

        let rec (|ConstantWithSign|_|) =
            function
            | Constant.FromText(stn) ->
                match stn.Text.[0] with
                | '@'
                | '-'
                | '+' -> Some()
                | _ -> None
            | Constant.Measure measure -> (|ConstantWithSign|_|) measure.Constant
            | Constant.Unit _ -> None

        match node.Expr with
        // E.g. + <@ 1 @>
        | Expr.Quote _ -> genWithSpace
        // E.g. !! @"foobar", because !!@ would be mistaken for an operator.
        | Expr.Constant(ConstantWithSign) -> genWithSpace
        // !- $"blah{s}"
        | Expr.InterpolatedStringExpr _ -> genWithSpace
        // We don't respect SpaceBeforeLowercaseInvocation here because it can alter the meaning of the code.
        // E.g. !-meh()
        | Expr.AppSingleParenArg appNode ->
            genSingleTextNode node.Operator
            +> genExpr appNode.FunctionExpr
            +> genExpr appNode.ArgExpr
        | _ -> genWithoutSpace
        |> genNode node
    | Expr.SameInfixApps node ->
        let shortExpr =
            genExpr node.LeadingExpr
            +> sepSpace
            +> col
                sepSpace
                node.SubsequentExpressions
                (fun (operator, rhs) -> genSingleTextNode operator +> sepSpace +> genExpr rhs)

        let multilineExpr =
            match node.SubsequentExpressions with
            | [] -> genExpr node.LeadingExpr
            | (operator, e2) :: es ->

            let m =
                Fantomas.FCS.Text.Range.unionRanges (Expr.Node node.LeadingExpr).Range (Expr.Node e2).Range

            genMultilineInfixExpr (ExprInfixAppNode(node.LeadingExpr, operator, e2, m))
            +> sepNln
            +> col
                sepNln
                es
                (fun (operator, e) ->
                    genSingleTextNode operator
                    +> sepNlnWhenWriteBeforeNewlineNotEmptyOr sepSpace
                    +> (fun ctx ->
                        match e with
                        | Expr.Lambda _ when
                            newLineInfixOps.Contains operator.Text
                            && ctx.Config.IndentSize <= operator.Text.Length
                            ->
                            // Special measure to account for https://github.com/fsprojects/fantomas/issues/870
                            (indent +> genExprInMultilineInfixExpr e +> unindent) ctx
                        | _ -> genExprInMultilineInfixExpr e ctx
                    )
                )

        let allExprs = node.LeadingExpr :: List.map snd node.SubsequentExpressions

        if requiresMultilineToPreserveSemantics allExprs then
            atCurrentColumn multilineExpr |> genNode node
        else
            fun ctx ->
                genNode
                    node
                    (atCurrentColumn (isShortExpression ctx.Config.MaxInfixOperatorExpression shortExpr multilineExpr))
                    ctx

    | Expr.InfixApp node ->
        let genRhsExpr e =
            match e with
            | Expr.Record _
            | Expr.AnonStructRecord _ -> atCurrentColumnIndent (genExpr e)
            | _ -> genExpr e

        let genShortInfixExpr =
            genExpr node.LeftHandSide
            +> sepSpace
            +> genSingleTextNode node.Operator
            +> sepNlnWhenWriteBeforeNewlineNotEmpty
            +> sepSpace
            +> genRhsExpr node.RightHandSide

        let isNoBreakInfixOp = noBreakInfixOps.Contains node.Operator.Text

        // Open-ended expressions (lambda, if-then-else, etc.) on the left-hand side of an infix operator should
        // always use the multiline layout to avoid any change in semantics.
        if isOpenEndedExpression node.LeftHandSide then
            genMultilineInfixExpr node |> genNode node
        // No-break operators (=, >, <, %, %%) cannot start a line at the column of the left-hand
        // side: there the parser reads `=`, `>` and `<` as the `=` of a binding, and reads `%` and
        // `%%` inside a quotation as a splice. So the operator either ends the line the left-hand
        // side is on, or takes a line of its own one level in.
        elif isNoBreakInfixOp then
            let genLeftHandSide: Context -> Context = genExpr node.LeftHandSide
            let genOperator: Context -> Context = genSingleTextNode node.Operator

            let genLongNoBreakInfixExpr (ctx: Context) : Context =
                // Someone who set `stroustrup` asked for a bracket to open on the line of what
                // precedes it, and that outranks the operator taking a line of its own. A comment
                // in front of the right-hand side forces a break, so the bracket cannot open there
                // after all. See #3428.
                let hugsOperator: bool =
                    isStroustrupStyleExpr ctx.Config node.RightHandSide
                    && not (hasWriteBeforeNewlineContent ctx)

                // When the left-hand side spans several lines, the operator has no line to end that
                // is not also the last line of the left-hand side, and the right-hand side would
                // start at the column that line ends at. The operator takes a line between the two
                // instead, which is what both style guides ask for in a long function signature.
                let operatorTakesItsOwnLine: bool =
                    not hugsOperator && futureNlnCheck genLeftHandSide ctx

                let layout: Context -> Context =
                    if operatorTakesItsOwnLine then
                        // One level in from the enclosing indent is not always past the column
                        // the left-hand side starts at: after `&& (` the two differ, and the
                        // operator on that column is offside. See #3463.
                        indentPast
                            ctx.Column
                            (genLeftHandSide
                             +> indent
                             +> sepNln
                             +> genOperator
                             +> sepNln
                             +> genRhsExpr node.RightHandSide
                             +> unindent)
                    else
                        // The right-hand side is indented when it moves down, so that a comment
                        // between it and the operator lands below the operator rather than at the
                        // column of the left-hand side, and so that the lines under an application
                        // or a chain are not read as a continuation of the left-hand side.
                        // See #2944.
                        genLeftHandSide
                        +> sepSpace
                        +> genOperator
                        +> sepNlnWhenWriteBeforeNewlineNotEmpty
                        +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup
                            genRhsExpr
                            node.RightHandSide

                layout ctx

            fun ctx ->
                genNode
                    node
                    (isShortExpression ctx.Config.MaxInfixOperatorExpression genShortInfixExpr genLongNoBreakInfixExpr)
                    ctx
        // All other infix operators place the operator at the start of the next line.
        else
            fun ctx ->
                genNode
                    node
                    (isShortExpression
                        ctx.Config.MaxInfixOperatorExpression
                        genShortInfixExpr
                        (genMultilineInfixExpr node))
                    ctx

    | Expr.IndexWithoutDot node ->
        let genIdentifierExpr =
            match node.Identifier with
            | Expr.AppSingleParenArg appNode -> genAppSingleParenArgExpr sepNone appNode
            | _ -> genExpr node.Identifier

        let genIndexExpr = genExpr node.Index

        genIdentifierExpr
        +> sepOpenLFixed
        +> expressionFitsOnRestOfLine genIndexExpr (atCurrentColumnIndent genIndexExpr)
        +> sepCloseLFixed
        |> genNode node

    | Expr.Chain node -> genChain node |> genNode node

    // fn (a, b, c)
    | Expr.AppSingleParenArg node when
        (match node.FunctionExpr with
         | Expr.IndexWithoutDot _ -> true
         | _ -> false)
        ->
        (genExpr node.FunctionExpr +> genExpr node.ArgExpr) |> genNode node
    | Expr.AppSingleParenArg node ->
        let addSpace = sepSpaceBeforeParenInFuncInvocation node.FunctionExpr node.ArgExpr
        genAppSingleParenArgExpr addSpace node

    // functionName arg1 arg2 (fun x y z -> ...)
    | Expr.AppWithLambda node ->
        let sepSpaceAfterFunctionName =
            match node.Arguments with
            | [] ->
                // We create a temporary fake paren node only for the sepSpaceBeforeParenInFuncInvocation call.
                let parenExpr =
                    mkExprParenNode
                        node.OpeningParen
                        (Expr.Null(SingleTextNode("", Fantomas.FCS.Text.Range.range0)))
                        node.ClosingParen
                        Fantomas.FCS.Text.Range.range0

                sepSpaceBeforeParenInFuncInvocation node.FunctionName parenExpr
            | _ -> sepSpace

        genAppWithLambda sepSpaceAfterFunctionName node

    | Expr.App node ->
        fun ctx ->
            match node with
            | EndsWithDualListApp ctx.Config (sequentialArgs: Expr list,
                                              firstList: ExprArrayOrListNode,
                                              lastList: ExprArrayOrListNode) ->
                let genArrayOrList = genArrayOrList false

                // check if everything else beside the last array/list fits on one line
                let singleLineTestExpr =
                    genExpr node.FunctionExpr
                    +> sepSpace
                    +> col sepSpace sequentialArgs genExpr
                    +> sepSpace
                    +> genArrayOrList firstList

                let short =
                    genExpr node.FunctionExpr
                    +> sepSpace
                    +> col sepSpace sequentialArgs genExpr
                    +> onlyIfNot sequentialArgs.IsEmpty sepSpace
                    +> genArrayOrList firstList
                    +> sepSpace
                    +> genArrayOrList lastList

                let long =
                    // check if everything besides both lists fits on one line
                    let singleLineTestExpr =
                        genExpr node.FunctionExpr +> sepSpace +> col sepSpace sequentialArgs genExpr

                    if futureNlnCheck singleLineTestExpr ctx then
                        genExpr node.FunctionExpr
                        +> indent
                        +> sepNln
                        +> col sepNln sequentialArgs genExpr
                        +> sepSpace
                        +> genArrayOrList firstList
                        +> sepSpace
                        +> genArrayOrList lastList
                        +> unindent
                    else
                        genExpr node.FunctionExpr
                        +> sepSpace
                        +> col sepSpace sequentialArgs genExpr
                        +> onlyIfNot sequentialArgs.IsEmpty sepSpace
                        +> genArrayOrList firstList
                        +> sepSpace
                        +> genArrayOrList lastList

                if futureNlnCheck singleLineTestExpr ctx then
                    long ctx
                else
                    short ctx

            | EndsWithSingleListApp ctx.Config (sequentialArgs: Expr list, arrayOrList: ExprArrayOrListNode) ->
                let genArrayOrList = genArrayOrList false

                // check if everything else beside the last array/list fits on one line
                let singleLineTestExpr =
                    genExpr node.FunctionExpr +> sepSpace +> col sepSpace sequentialArgs genExpr

                let short =
                    genExpr node.FunctionExpr
                    +> sepSpace
                    +> col sepSpace sequentialArgs genExpr
                    +> onlyIfNot sequentialArgs.IsEmpty sepSpace
                    +> genArrayOrList arrayOrList

                let long =
                    genExpr node.FunctionExpr
                    +> indent
                    +> sepNln
                    +> col sepNln sequentialArgs genExpr
                    +> onlyIfNot sequentialArgs.IsEmpty sepNln
                    +> genArrayOrList arrayOrList
                    +> unindent

                if futureNlnCheck singleLineTestExpr ctx then
                    long ctx
                else
                    short ctx

            | EndsWithSingleRecordApp ctx.Config (sequentialArgs: Expr list, recordOrAnonRecord) ->
                // check if everything else beside the last array/list fits on one line
                let singleLineTestExpr =
                    genExpr node.FunctionExpr +> sepSpace +> col sepSpace sequentialArgs genExpr

                let short =
                    genExpr node.FunctionExpr
                    +> sepSpace
                    +> col sepSpace sequentialArgs genExpr
                    +> onlyIfNot sequentialArgs.IsEmpty sepSpace
                    +> genExpr recordOrAnonRecord

                let long =
                    genExpr node.FunctionExpr
                    +> indent
                    +> sepNln
                    +> col sepNln sequentialArgs genExpr
                    +> onlyIfNot sequentialArgs.IsEmpty sepNln
                    +> genExpr recordOrAnonRecord
                    +> unindent

                if futureNlnCheck singleLineTestExpr ctx then
                    long ctx
                else
                    short ctx
            | _ ->
                let shortExpression =
                    let sep ctx =
                        match node.Arguments with
                        | [] -> ctx
                        | [ singleArg ] -> sepSpaceBeforeParenInFuncInvocation node.FunctionExpr singleArg ctx
                        | _ -> sepSpace ctx

                    genExpr node.FunctionExpr +> sep +> col sepSpace node.Arguments genExpr

                let longExpression (ctx: Context) =
                    let startColumn = ctx.Column

                    let ensureArgumentsAreNotAlignedWithFunctionName f (ctx: Context) =
                        let nextColumn =
                            Math.Max(ctx.WriterModel.AtColumn, ctx.WriterModel.Indent)
                            + ctx.Config.IndentSize

                        if startColumn = nextColumn then
                            (indent +> indent +> sepNln +> f +> unindent +> unindent) ctx
                        else
                            indentSepNlnUnindent f ctx

                    (genExpr node.FunctionExpr
                     +> ensureArgumentsAreNotAlignedWithFunctionName (col sepNln node.Arguments genExpr))
                        ctx

                expressionFitsOnRestOfLine shortExpression longExpression ctx

        |> genNode node
    | Expr.TypeApp node ->
        genPrefixApp (genExpr node.Identifier) node.LessThan node.TypeParameters sepNone node.GreaterThan
        |> genNode node
    | Expr.TryWithSingleClause node ->
        let genClause =
            let clauseNode = node.Clause

            leadingExpressionResult
                (enterNode clauseNode
                 +> optSingle (fun bar -> genNode bar sepNone) clauseNode.Bar)
                (fun ((linesBefore, _), (linesAfter, _)) ctx ->
                    if not ctx.Config.ExperimentalBetterPatterns then
                        // Trivia put the clause on a line of its own, so it gets a bar.
                        (onlyIf (linesAfter > linesBefore || hasWriteBeforeNewlineContent ctx) sepBar
                         +> genPatInClause clauseNode.Pattern)
                            ctx
                    elif linesAfter > linesBefore || hasWriteBeforeNewlineContent ctx then
                        // with
                        // // trivia
                        // SynExpr.App(
                        //     a = a
                        // ) ->    no bar, so the closer goes back to where the pattern starts
                        // A line comment after the bar the input had still needs its line ended.
                        (onlyIf (hasWriteBeforeNewlineContent ctx) sepNln
                         +> BetterPatterns.genPatBetter clauseNode.Pattern)
                            ctx
                    else
                        // with SynExpr.App(
                        //         a = a
                        //     ) ->    a closer may start one column left of the pattern, no further,
                        //             so the closer goes strictly past two columns left of the pattern
                        indentPast
                            (ctx.Column - 2)
                            (indent +> BetterPatterns.genPatBetter clauseNode.Pattern +> unindent)
                            ctx
                )
            +> optSingle
                (fun (whenNode, e) ->
                    sepSpace
                    +> genSingleTextNode whenNode
                    +> expressionFitsOnRestOfLine
                        (sepSpace +> genExpr e)
                        (fun ctx ->
                            // See https://github.com/fsprojects/fantomas/issues/2784
                            let doubleIndent = ctx.Config.IndentSize < 4

                            (indent
                             +> onlyIf doubleIndent indent
                             +> sepNln
                             +> genExpr e
                             +> unindent
                             +> onlyIf doubleIndent unindent)
                                ctx
                        )
                )
                clauseNode.WhenExpr
            +> sepSpace
            +> genSingleTextNodeWithSpaceSuffix sepSpace clauseNode.Arrow
            +> indentSepNlnUnindentUnlessStroustrup genExpr clauseNode.BodyExpr
            +> leaveNode clauseNode

        atCurrentColumn (
            genSingleTextNode node.Try
            +> indentSepNlnUnindent (genExpr node.TryExpr)
            +> sepNlnUnlessLastEventIsNewline
            +> genSingleTextNode node.With
            +> sepSpace
            +> genClause
        )
        |> genNode node
    | Expr.TryWith node ->
        atCurrentColumn (
            genSingleTextNode node.Try
            +> indentSepNlnUnindent (genExpr node.TryExpr)
            +> sepNlnUnlessLastEventIsNewline
            +> genSingleTextNode node.With
            +> sepNln
            +> col sepNlnUnlessLastEventIsNewline node.Clauses (genClause false)
        )
        |> genNode node
    | Expr.TryFinally node ->
        atCurrentColumn (
            genSingleTextNode node.Try
            +> indentSepNlnUnindent (genExpr node.TryExpr)
            +> sepNlnUnlessLastEventIsNewline
            +> genSingleTextNode node.Finally
            +> indentSepNlnUnindent (genExpr node.FinallyExpr)
        )
        |> genNode node
    | Expr.IfThen node ->
        leadingExpressionResult
            (genIfStart node.If node.IfExpr node.Then)
            (fun ((lineCountBefore, columnBefore), (lineCountAfter, columnAfter)) ctx ->
                // Check if the `if expr then` is already multiline or cross the max_line_length.
                let isMultiline =
                    lineCountAfter > lineCountBefore || columnAfter > ctx.Config.MaxLineLength

                if isMultiline then
                    indentSepNlnUnindent (genExpr node.ThenExpr) ctx
                else

                // Check if the entire expression is will still fit on one line, respecting MaxIfThenShortWidth
                let remainingMaxLength =
                    ctx.Config.MaxIfThenShortWidth - (columnAfter - columnBefore)

                isShortExpression
                    remainingMaxLength
                    (sepSpace +> genExpr node.ThenExpr)
                    (indentSepNlnUnindent (genExpr node.ThenExpr))
                    ctx
            )
        |> atCurrentColumnIndent
        |> genNode node
    | Expr.IfThenElse node ->
        leadingExpressionResult
            (genIfStart node.If node.IfExpr node.Then)
            (fun ((lineCountBefore, columnBefore), (lineCountAfter, columnAfter)) ctx ->
                let long =
                    indentSepNlnUnindent (genExpr node.ThenExpr)
                    +> sepNlnUnlessLastEventIsNewline
                    +> genSingleTextNode node.Else
                    +> genKeepIdentIfThenElse node.If node.Else node.ElseExpr

                // Check if the `if expr then` is already multiline or cross the max_line_length.
                let isMultiline =
                    lineCountAfter > lineCountBefore || columnAfter > ctx.Config.MaxLineLength

                // If the `thenExpr` is also an SynExpr.IfThenElse, it will not be valid code if put on one line.
                // ex: if cond then if a then b else c else e2
                let thenExprIsIfThenElse = isIfThenElse node.ThenExpr

                if isMultiline || thenExprIsIfThenElse then
                    long ctx
                else

                // Check if the entire expression is will still fit on one line, respecting MaxIfThenShortWidth
                let remainingMaxLength =
                    ctx.Config.MaxIfThenElseShortWidth - (columnAfter - columnBefore)

                isShortExpression
                    remainingMaxLength
                    (sepSpace
                     +> genExpr node.ThenExpr
                     +> sepSpace
                     +> genSingleTextNode node.Else
                     +> sepSpace
                     +> genExpr node.ElseExpr)
                    long
                    ctx
            )
        |> atCurrentColumnIndent
        |> genNode node
    | Expr.IfThenElif node ->
        // multiple branches but no else expr
        // use the same threshold check as for if-then
        // Everything should fit on one line
        let areAllShort ctx =
            let anyThenExprIsIfThenElse =
                node.Branches |> List.exists (fun node -> isIfThenElse node.ThenExpr)

            let checkIfLine (node: ExprIfThenNode) =
                genIfStart node.If node.IfExpr node.Then +> sepSpace +> genExpr node.ThenExpr

            let linesToCheck =
                match node.Else with
                | None -> List.map checkIfLine node.Branches
                | Some(elseNode, elseExpr) ->

                // This may appear a bit odd that we are adding the `else elseExpr` before the `if expr then expr` lines but purely for this check this doesn't matter.
                // Each lines needs to fit on one line in order for us to format the short way
                (genSingleTextNode elseNode +> sepSpace +> genExpr elseExpr)
                :: (List.map checkIfLine node.Branches)

            let lineCheck () =
                linesToCheck
                |> List.forall (fun lineCheck ->
                    let maxWidth =
                        if node.Else.IsSome then
                            ctx.Config.MaxIfThenElseShortWidth
                        else
                            ctx.Config.MaxIfThenShortWidth

                    not (exceedsWidth maxWidth lineCheck ctx)
                )

            not anyThenExprIsIfThenElse && lineCheck ()

        let shortExpr =
            col
                sepNln
                node.Branches
                (fun (node: ExprIfThenNode) ->
                    genIfStart node.If node.IfExpr node.Then +> sepSpace +> genExpr node.ThenExpr
                    |> genNode node
                )
            +> optSingle
                (fun (elseNode, elseExpr) -> sepNln +> genSingleTextNode elseNode +> sepSpace +> genExpr elseExpr)
                node.Else

        let longExpr =
            col
                sepNlnUnlessLastEventIsNewline
                node.Branches
                (fun (node: ExprIfThenNode) ->
                    genIfStart node.If node.IfExpr node.Then
                    +> indentSepNlnUnindent (genExpr node.ThenExpr)
                    |> genNode node
                )
            +> optSingle
                (fun (elseNode, elseExpr) ->
                    let genKeepIdent =
                        let branch = List.last node.Branches
                        genKeepIdentIfThenElse branch.If elseNode elseExpr

                    sepNlnUnlessLastEventIsNewline +> genSingleTextNode elseNode +> genKeepIdent
                )
                node.Else

        ifElseCtx areAllShort shortExpr longExpr
        |> atCurrentColumnIndent
        |> genNode node
    | Expr.Ident node -> genSingleTextNode node
    | Expr.OptVar node ->
        onlyIf node.IsOptional (!-"?") +> genIdentListNode node.Identifier
        |> genNode node
    | Expr.LongIdentSet node ->
        genIdentListNode node.Identifier
        +> sepArrowRev
        +> autoIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup genExpr node.Expr
        |> genNode node
    | Expr.DotIndexedSet node ->
        let genDotIndexedSet =
            genExpr node.ObjectExpr
            +> !-".["
            +> genExpr node.Index
            +> !-"] <- "
            +> autoIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup genExpr node.Value

        let genDotIndexedSetWithApp funcExpr argExpr (appNode: Node) =
            let short = funcExpr +> genExpr argExpr |> genNode appNode

            let idx =
                !-"." +> sepOpenLFixed +> genExpr node.Index +> sepCloseLFixed +> sepArrowRev

            let long ctx =
                let multiline =
                    funcExpr +> genMultilineFunctionApplicationArguments argExpr |> genNode appNode

                if futureNlnCheck (short +> idx) ctx then
                    multiline ctx
                else
                    short ctx

            expressionFitsOnRestOfLine
                (short +> idx +> genExpr node.Value)
                (long
                 +> idx
                 +> autoIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup genExpr node.Value)

        match node.ObjectExpr with
        | Expr.App appNode ->
            match appNode.Arguments with
            | [ Expr.Constant(Constant.Unit _) as ux ] ->
                genDotIndexedSetWithApp (genExpr appNode.FunctionExpr) ux appNode
            | _ -> genDotIndexedSet

        | Expr.AppSingleParenArg appNode ->
            genDotIndexedSetWithApp (genExpr appNode.FunctionExpr) appNode.ArgExpr appNode

        // An indexed set on a chain ending in a paren call (`foo.Bar(args).[i] <- v`):
        // treat the receiver + method as the function and the terminal parens as the
        // argument, so the arguments can break when the whole statement is too long.
        | Expr.Chain chainNode ->
            match chainNode.Terminal with
            | ChainTerminal.SpaceAllowed(ChainCall.Paren parenNode)
            | ChainTerminal.NoSpaceAllowed(ChainCall.Paren parenNode) ->
                let funcExpr = genExpr chainNode.Head +> col sepNone chainNode.Segments genSegment
                genDotIndexedSetWithApp funcExpr (Expr.Paren parenNode) chainNode
            | _ -> genDotIndexedSet

        | _ -> genDotIndexedSet
        |> genNode node
    | Expr.NamedIndexedPropertySet node ->
        match node.Index with
        | Expr.ArrayOrList arrayNode when arrayNode.Elements.Length = 1 ->
            genIdentListNode node.Identifier
            +> genSingleTextNode arrayNode.Opening
            +> col sepNone arrayNode.Elements genExpr
            +> genSingleTextNode arrayNode.Closing
            +> sepArrowRev
            +> autoIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.Value)
        | _ ->
            let sep =
                match node.Index with
                | Expr.Constant _
                | Expr.Ident _
                | Expr.OptVar _
                // A dotted access index (`a.B c.DE`) is now a chain; it still needs the
                // separating space, since a chain never opens with a bracket.
                | Expr.Chain _ -> sepSpace
                | _ -> sepNone

            genIdentListNode node.Identifier
            +> sep
            +> genExpr node.Index
            +> sepArrowRev
            +> autoIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.Value)
        |> genNode node
    | Expr.DotNamedIndexedPropertySet node ->
        genExpr node.Identifier
        +> sepDot
        +> genIdentListNode node.Name
        +> genExpr node.Property
        +> sepArrowRev
        +> autoIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.Set)
        |> genNode node
    | Expr.Set node ->
        genExpr node.Identifier
        +> sepArrowRev
        +> autoIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup genExpr node.Set
        |> genNode node
    | Expr.LibraryOnlyStaticOptimization node ->
        genExpr node.OptimizedExpr
        +> onlyIfNot node.Constraints.IsEmpty (!-" when ")
        +> col
            (sepSpace +> wordAndFixed +> sepSpace)
            node.Constraints
            (function
            | StaticOptimizationConstraint.WhenTyparIsStruct t -> genSingleTextNode t +> !-" struct"
            | StaticOptimizationConstraint.WhenTyparTyconEqualsTycon n ->
                genSingleTextNode n.TypeParameter +> sepColon +> sepSpace +> genType n.Type
            )
        +> sepEq
        +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.Expr)
        |> genNode node
    | Expr.InterpolatedStringExpr node ->
        let genInterpolatedFillExpr expr =
            fun ctx ->
                let currentConfig = ctx.Config

                let interpolatedConfig =
                    { currentConfig with
                        // override the max line length for the interpolated expression.
                        // this is to avoid scenarios where the long / multiline format of the expression will be used
                        // where the construct is this short
                        // see unit test ``construct url with Fable``
                        MaxLineLength = ctx.WriterModel.Column + ctx.Config.MaxLineLength
                    }

                genExpr expr { ctx with Config = interpolatedConfig }
                // Restore the existing configuration after printing the interpolated expression
                |> fun ctx -> { ctx with Config = currentConfig }
            |> atCurrentColumnIndent

        col
            sepNone
            node.Parts
            (fun part ->
                match part with
                | Choice1Of2 stringNode -> genSingleTextNode stringNode
                | Choice2Of2 fillNode ->
                    fun ctx ->
                        let sep =
                            match fillNode.Expr with
                            | Expr.AnonStructRecord _
                            | Expr.Record _
                            | Expr.Computation _ -> sepSpace
                            | _ -> sepNone

                        let genFill =
                            sep
                            +> genInterpolatedFillExpr fillNode.Expr
                            +> sep
                            +> optSingle (fun format -> sepColonFixed +> genSingleTextNode format) fillNode.Ident

                        genFill ctx
            )
        |> genNode node
    | Expr.IndexRangeWildcard node -> genSingleTextNode node
    | Expr.TripleNumberIndexRange node ->
        let isNegativeFloat (text: string) =
            text.StartsWith("-", StringComparison.Ordinal) && text.Contains(".")

        let genDots (before: SingleTextNode) (dots: SingleTextNode) (after: SingleTextNode) =
            if not (isNegativeFloat before.Text) && not (isNegativeFloat after.Text) then
                genSingleTextNode dots
            else
                sepSpace +> genSingleTextNode dots +> sepSpace

        genSingleTextNode node.Start
        +> genDots node.Start node.StartDots node.Center
        +> genSingleTextNode node.Center
        +> genDots node.Center node.EndDots node.EndDots
        +> genSingleTextNode node.End
        |> genNode node
    | Expr.IndexRange node ->
        optSingle genExpr node.From
        +> genSingleTextNode node.Dots
        +> optSingle genExpr node.To
        |> genNode node
    | Expr.IndexFromEnd node -> !-"^" +> genExpr node.Expr |> genNode node
    | Expr.Typar node -> genSingleTextNode node
    | Expr.BeginEnd node ->
        let short =
            genSingleTextNode node.Begin
            +> sepSpace
            +> genExpr node.Expr
            +> sepSpace
            +> genSingleTextNode node.End

        let long =
            genSingleTextNode node.Begin
            +> indentSepNlnUnindent (genExpr node.Expr)
            +> sepNlnUnlessLastEventIsNewline
            +> genSingleTextNode node.End

        expressionFitsOnRestOfLine short long |> genNode node
    | Expr.ExplicitConstructorThenExpr node ->
        genSingleTextNode node.Then
        +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.Expr)
        |> genNode node

let genQuoteExpr (node: ExprQuoteNode) =
    genSingleTextNode node.OpenToken
    +> sepSpace
    +> expressionFitsOnRestOfLine (genExpr node.Expr) (indent +> sepNln +> genExpr node.Expr +> unindent +> sepNln)
    +> sepSpace
    +> genSingleTextNode node.CloseToken
    |> genNode node

/// <summary>
/// Prints the inside of an update record expression.
/// This function does not print the opening and closing braces.
/// </summary>
/// <param name="addAdditionalIndent">Should there be an additional indent after the `with` keyword.</param>
/// <param name="fieldsExpr">Record fields.</param>
/// <param name="copyExpr">Expression before the `with` keyword.</param>
let genMultilineRecordCopyExpr (addAdditionalIndent: bool) fieldsExpr copyExpr =
    atCurrentColumnIndent (genExpr copyExpr)
    +> !-" with"
    +> indent
    +> onlyIf addAdditionalIndent indent
    +> sepNln
    +> fieldsExpr
    +> onlyIf addAdditionalIndent unindent
    +> unindentWithTriviaAwareness

/// Special case for record fields in Cramped mode.
/// The caller should have already verified that the settings do indeed specify Cramped.
let genRecordFieldNameCramped (alreadyIndentedFurther: bool) (node: RecordFieldNode) =
    atCurrentColumn (
        enterNode node
        +> genIdentListNode node.FieldName
        +> sepSpace
        +> genSingleTextNode node.Equals
    )
    +> (fun ctx ->
        // See: https://github.com/fsprojects/fantomas/issues/2801
        let addAdditionIndent = not alreadyIndentedFurther && ctx.Config.IndentSize < 3

        let genBodyExpr e =
            if addAdditionIndent then
                sepSpaceOrDoubleIndentAndNlnIfExpressionExceedsPageWidth (genExpr e)
            else
                sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genExpr e)

        genBodyExpr node.Expr ctx
    )
    +> leaveNode node

let genRecordFieldNameAligned (node: RecordFieldNode) =
    atCurrentColumn (
        enterNode node
        +> genIdentListNode node.FieldName
        +> sepSpace
        +> genSingleTextNode node.Equals
    )
    +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup genExpr node.Expr
    +> leaveNode node

/// Print `...source`. Nothing may come between the dots and the expression, so unlike a field
/// there is no break to decide here, the source expression breaks on its own if it has to.
let genExprSpreadNode (node: ExprSpreadNode) =
    genSingleTextNode node.Dots +> genExpr node.Expr |> genNode node

/// Print one item of a record or anonymous record expression, using the given field printer for
/// fields. Every field printer variant shares the same spread printer.
let genExprRecordFieldOrSpread
    (genRecordField: RecordFieldNode -> Context -> Context)
    (item: ExprRecordFieldOrSpread)
    : Context -> Context
    =
    match item with
    | ExprRecordFieldOrSpread.Field node -> genRecordField node
    | ExprRecordFieldOrSpread.Spread node -> genExprSpreadNode node

let genMultilineRecordFieldsExpr
    (genRecordField: RecordFieldNode -> Context -> Context)
    (node: ExprRecordBaseNode)
    : Context -> Context
    =
    col sepNlnUnlessLastEventIsNewline node.Fields (genExprRecordFieldOrSpread genRecordField)

/// <summary>
/// Print a (anonymous) record with additional information as a single line.
/// </summary>
/// <param name="genExtra">Either the `expr with` or `inherit T`.</param>
/// <param name="node">ExprRecordBaseNode</param>
let genSmallRecordBaseExpr genExtra (node: ExprRecordBaseNode) =
    genSingleTextNode node.OpeningBrace
    +> addSpaceIfSpaceAroundDelimiter
    +> genExtra
    +> coli
        sepSemi
        node.Fields
        (fun _i item ->
            match item with
            | ExprRecordFieldOrSpread.Spread node -> genExprSpreadNode node
            | ExprRecordFieldOrSpread.Field rf ->
                genIdentListNode rf.FieldName
                +> sepSpace
                +> genSingleTextNode rf.Equals
                +> sepSpace
                +> genExpr rf.Expr
                |> genNode rf
        )
    +> addSpaceIfSpaceAroundDelimiter
    +> genSingleTextNode node.ClosingBrace

let genSmallRecordNode (node: ExprRecordNode) =
    genSmallRecordBaseExpr
        (match node.CopyInfo with
         | Some we -> genExpr we +> !-" with "
         | None -> sepNone)
        node

/// <summary>
/// Print a multiline ExprRecordNode.
/// <para>
/// The fields of a copy expression behind the opening brace go in by whole levels until they are past it,
/// whatever the length of the opening brace and the `indent_size`.
/// </para>
/// </summary>
/// <param name="breakAfterOpeningBrace">
/// Start the copy expression on the line after the opening brace in the Aligned style, as Stroustrup always does.
/// Cramped keeps it behind the brace, and a record without a copy expression has nothing to move.
/// </param>
/// <param name="node">The ExprRecordNode</param>
/// <param name="ctx">Context</param>
let genMultilineRecord (breakAfterOpeningBrace: bool) (node: ExprRecordNode) (ctx: Context) : Context =
    let expressionStartColumn = ctx.Column
    let openBraceLength = node.OpeningBrace.Text.Length

    let targetColumn =
        expressionStartColumn
        + (if ctx.Config.SpaceAroundDelimiter then
               openBraceLength + 1
           else
               openBraceLength)

    let genMultilineAlignBrackets =
        let fieldsExpr = genMultilineRecordFieldsExpr genRecordFieldNameAligned node

        match node.CopyInfo with
        | Some ci ->
            let genBraceAndCopy: Context -> Context =
                if ctx.Config.IsStroustrupStyle || breakAfterOpeningBrace then
                    let additionalIndent: bool = ctx.Config.IndentSize < 3

                    genSingleTextNodeSuffixDelimiter node.OpeningBrace
                    +> indent
                    +> sepNln
                    +> genMultilineRecordCopyExpr additionalIndent fieldsExpr ci
                    +> unindentWithTriviaAwareness
                else
                    // The fields go in by whole levels until they are past the copy expression:
                    // ({| source with
                    //         A = 1 // column 8, as 4 is offside of `source`
                    // |})
                    indentPast
                        targetColumn
                        (genSingleTextNodeSuffixDelimiter node.OpeningBrace
                         +> sepNlnWhenWriteBeforeNewlineNotEmpty // comment after curly brace
                         +> genMultilineRecordCopyExpr false fieldsExpr ci)

            genBraceAndCopy
            +> sepNlnUnlessLastEventIsNewline
            +> genSingleTextNode node.ClosingBrace
        | None ->
            genSingleTextNode node.OpeningBrace
            +> indentSepNlnUnindent fieldsExpr
            +> ifElseCtx lastWriteEventIsNewline sepNone sepNln
            +> genSingleTextNode node.ClosingBrace

    let genMultilineCramped =
        let genFields =
            match node.CopyInfo with
            | Some we ->
                genMultilineRecordCopyExpr false (genMultilineRecordFieldsExpr (genRecordFieldNameCramped true) node) we
            | None ->
                fun (ctx: Context) ->
                    col
                        sepNln
                        node.Fields
                        (fun e ->
                            // Add spaces to ensure the record field (incl trivia) starts at the right column.
                            addFixedSpaces targetColumn
                            // Potential indentations will be in relation to the opening curly brace.
                            +> genExprRecordFieldOrSpread (genRecordFieldNameCramped false) e
                        )
                        ctx

        // Edge case scenario to make sure that the closing brace is not before the opening one
        // See unit test "multiline string before closing brace"
        let genClosingBrace ctx =
            let genClosingBrace =
                addFixedSpaces expressionStartColumn +> genSingleTextNode node.ClosingBrace

            ifElseCtx lastWriteEventIsNewline genClosingBrace (addSpaceIfSpaceAroundDelimiter +> genClosingBrace) ctx

        match node.CopyInfo with
        | Some _ ->
            // The fields go in by whole levels until they are past the copy expression:
            // struct {| source with
            //             A = 1 // column 12, as 8 is offside of `source`
            //             B = 2 |}
            indentPast
                targetColumn
                (genSingleTextNode node.OpeningBrace
                 +> sepNlnWhenWriteBeforeNewlineNotEmptyOr addSpaceIfSpaceAroundDelimiter // comment after curly brace
                 +> genFields)
            +> genClosingBrace
        | None ->
            atCurrentColumn (
                genSingleTextNodeSuffixDelimiter node.OpeningBrace
                +> sepNlnWhenWriteBeforeNewlineNotEmpty // comment after curly brace
                +> genFields
                +> sepNlnWhenWriteBeforeNewlineNotEmpty
                +> genClosingBrace
            )

    ifAlignOrStroustrupBrackets genMultilineAlignBrackets genMultilineCramped ctx

/// <summary>
/// Print a record or anonymous record <em>expression</em>, choosing between the single line and the
/// multiline rendering. This is the expression form, <c>{ A = 1 }</c>, not the record representation
/// of a type definition.
/// </summary>
/// <remarks>
/// The choice is not purely about width. When any item holds an expression that would change meaning
/// on one line, the multiline rendering is forced regardless of how short the record is. Spread items
/// take part in that check through their source expression.
/// </remarks>
/// <param name="smallRecordExpr">The single line rendering, including the braces.</param>
/// <param name="multilineRecordExpr">The multiline rendering, including the braces.</param>
/// <param name="node">The record, anonymous record or inherit-record expression node.</param>
/// <param name="ctx">Context</param>
let genRecordExpression
    (smallRecordExpr: Context -> Context)
    (multilineRecordExpr: Context -> Context)
    (node: ExprRecordBaseNode)
    (ctx: Context)
    : Context
    =
    let fieldExprs =
        node.Fields
        |> List.map (
            function
            | ExprRecordFieldOrSpread.Field rf -> rf.Expr
            | ExprRecordFieldOrSpread.Spread spread -> spread.Expr
        )

    if requiresMultilineToPreserveSemantics fieldExprs then
        genNode node multilineRecordExpr ctx
    else

    let size = getRecordSize ctx node.Fields
    genNode node (isSmallExpression size smallRecordExpr multilineRecordExpr) ctx

let genArrayOrList (preferMultilineCramped: bool) (node: ExprArrayOrListNode) =
    if node.Elements.IsEmpty then
        fun ctx ->
            (genSingleTextNode node.Opening
             +> (fun afterOpeningCtx ->
                 // When the closing bracket has trivia (blank lines, comments) and we are using Stroustrup style,
                 // the trivia needs to be indented inside the brackets. See 3098.
                 if
                     node.Closing.HasContentBefore
                     && afterOpeningCtx.Config.MultilineBracketStyle = Stroustrup
                 then
                     (indent +> genSingleTextNode node.Closing +> unindent) afterOpeningCtx
                 else
                     (genSingleTextNode node.Closing) afterOpeningCtx
             )
             |> genNode node)
                ctx
    else
        let smallExpression =
            genSingleTextNode node.Opening
            +> addSpaceIfSpaceAroundDelimiter
            +> col sepSemi node.Elements genExpr
            +> addSpaceIfSpaceAroundDelimiter
            +> genSingleTextNode node.Closing

        let multilineExpression =
            let genMultiLineArrayOrListAlignBrackets =
                genSingleTextNode node.Opening
                +> indent
                +> sepNlnUnlessLastEventIsNewline
                +> col sepNln node.Elements genExpr
                +> unindentWithTriviaAwareness
                +> sepNlnUnlessLastEventIsNewline
                +> genSingleTextNode node.Closing

            let genMultiLineArrayOrListCramped =
                genSingleTextNodeSuffixDelimiter node.Opening
                +> atCurrentColumnIndent (
                    sepNlnWhenWriteBeforeNewlineNotEmpty
                    +> col sepNlnUnlessLastEventIsNewline node.Elements genExpr
                    +> (enterNode node.Closing
                        +> (fun ctx ->
                            let isFixed = lastWriteEventIsNewline ctx

                            (onlyIfNot isFixed sepSpace
                             +> genSingleTextNodeText node.Closing
                             +> leaveNode node.Closing)
                                ctx
                        ))
                )

            ifElse preferMultilineCramped genMultiLineArrayOrListCramped genMultiLineArrayOrListAlignBrackets

        fun ctx ->
            if requiresMultilineToPreserveSemantics node.Elements then
                multilineExpression ctx
            else

            let size = getListOrArrayExprSize ctx ctx.Config.MaxArrayOrListWidth node.Elements
            isSmallExpression size smallExpression multilineExpression ctx
        |> genNode node

let genMultilineFunctionApplicationArguments (argExpr: Expr) =
    let argsInsideParenthesis (parenNode: ExprParenNode) f =
        genSingleTextNode parenNode.OpeningParen
        +> indentSepNlnUnindent f
        +> sepNlnUnlessLastEventIsNewline
        +> genSingleTextNode parenNode.ClosingParen
        |> genNode parenNode

    let genExpr e =
        match e with
        | Expr.InfixApp infixNode when (infixNode.Operator.Text = "=") -> genNamedArgumentExpr infixNode
        | _ -> genExpr e

    match argExpr with
    | Expr.Paren parenNode ->
        match parenNode.Expr with
        | Expr.Tuple tupleNode ->
            genTupleMultiline tupleNode
            |> genNode tupleNode
            |> argsInsideParenthesis parenNode
        | _ -> genExpr parenNode.Expr |> argsInsideParenthesis parenNode
    | _ -> genExpr argExpr

let genTupleExpr (node: ExprTupleNode) =
    let shortExpression =
        coli
            sepNone
            node.Items
            (fun _i c ->
                match c with
                | Choice1Of2 e -> genExpr e
                | Choice2Of2 comma -> genSingleTextNode comma +> addSpaceIfSpaceAfterComma
            )

    let longExpression = genTupleMultiline node

    let exprs =
        node.Items
        |> List.choose (
            function
            | Choice1Of2 e -> Some e
            | _ -> None
        )

    if requiresMultilineToPreserveSemantics exprs then
        atCurrentColumn longExpression |> genNode node
    else
        atCurrentColumn (expressionFitsOnRestOfLine shortExpression longExpression)
        |> genNode node

let genTupleMultiline (node: ExprTupleNode) =
    let exprs =
        node.Items
        |> List.choose (
            function
            | Choice1Of2 e -> Some e
            | _ -> None
        )

    // When a non-last element is open-ended (lambda, if-then-else, match, ...),
    // the comma must start a new line so that it isn't swallowed by the preceding expression.
    let commaLeading = requiresMultilineToPreserveSemantics exprs

    let genItem _idx =
        function
        | Choice1Of2 e ->
            match e with
            | Expr.InfixApp node when (node.Operator.Text = "=") -> genNamedArgumentExpr node
            | _ -> genExpr e
        | Choice2Of2 comma ->
            if commaLeading then
                sepNln +> genSingleTextNode comma +> sepSpace
            else
                genSingleTextNode comma +> sepNln

    coli sepNone node.Items genItem

let genNamedArgumentExpr (node: ExprInfixAppNode) =
    let short =
        genExpr node.LeftHandSide
        +> sepSpace
        +> genSingleTextNode node.Operator
        +> sepSpace
        +> genExpr node.RightHandSide

    let long =
        genExpr node.LeftHandSide
        +> sepSpace
        +> genSingleTextNode node.Operator
        +> indentSepNlnUnindentUnlessStroustrup (fun e -> sepSpace +> genExpr e) node.RightHandSide

    expressionFitsOnRestOfLine short long |> genNode node

let genLambdaAux (includeClosingParen: bool) (node: ExprLambdaNode) =
    let genPats =
        let shortPats = sepSpace +> col sepSpace node.Parameters genPat

        let longPats (ctx: Context) =
            // If the current column already is larger than the next indent,
            // we need to write the parameters fixed on the current column.
            if ctx.Column > ctx.WriterModel.Indent + ctx.Config.IndentSize then
                (sepSpace +> atCurrentColumn (sepNln +> col sepNln node.Parameters genPat)) ctx
            else
                indentSepNlnUnindent (col sepNln node.Parameters genPat) ctx

        expressionFitsOnRestOfLine shortPats longPats

    genSingleTextNode node.Fun
    +> genPats
    +> sepSpace
    +> genSingleTextNode node.Arrow
    +> (fun ctx ->
        let maxLineLength = ctx.Config.MaxLineLength

        let ctx =
            // In this check we want to write the lambda body in one line.
            // Depending on `includeClosingParen` we want to check if the closing parenthesis also still fits on the remainder of the current line.
            if not includeClosingParen then
                ctx
            else

            // ...fun a -> expr)
            // This is to prevent the edge case where the lambda fits on one line but the closing parenthesis would go over the max_line_length.
            { ctx with
                Config =
                    { ctx.Config with
                        MaxLineLength = maxLineLength - 1
                    }
            }

        if hasWriteBeforeNewlineContent ctx then
            indentSepNlnUnindent (genExpr node.Expr) ctx
        else
            sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup genExpr node.Expr ctx
        |> fun ctx ->
            // Afterwards we do need to reset the max_line_length to the original value.
            { ctx with
                Config =
                    { ctx.Config with
                        MaxLineLength = maxLineLength
                    }
            }
    )
    |> genNode node

let genLambda = genLambdaAux false
let genLambdaWithParen = genLambdaAux true

let genAppSingleParenArgExpr (addSpace: Context -> Context) (node: ExprAppSingleParenArgNode) =
    let short = genExpr node.FunctionExpr +> addSpace +> genExpr node.ArgExpr

    let long ctx =
        let genDefaultLong =
            genExpr node.FunctionExpr
            +> addSpace
            +> genMultilineFunctionApplicationArguments node.ArgExpr

        match node.ArgExpr with
        | Expr.Paren parenNode when parenNode.HasContentBefore ->
            // We make a copy of the parenthesis argument (without the trivia being copied).
            // Then we check if that is multiline or not.
            let parenNode' =
                mkExprParenNode parenNode.OpeningParen parenNode.Expr parenNode.ClosingParen parenNode.Range

            let isSingleLineWithoutTriviaBefore = futureNlnCheck (genExpr parenNode') ctx

            if not isSingleLineWithoutTriviaBefore then
                (genExpr node.FunctionExpr +> indentSepNlnUnindent (genExpr node.ArgExpr)) ctx
            else
                (genExpr node.FunctionExpr
                 +> indentSepNlnUnindent (genMultilineFunctionApplicationArguments node.ArgExpr))
                    ctx
        | _ -> genDefaultLong ctx

    expressionFitsOnRestOfLine short long |> genNode node

let genClauses (clauses: MatchClauseNode list) =
    let lastIndex = clauses.Length - 1

    coli
        sepNlnUnlessLastEventIsNewline
        clauses
        (fun idx clause ->
            let isLastItem = lastIndex = idx
            genClause isLastItem clause
        )

let genClause (isLastItem: bool) (node: MatchClauseNode) (ctx: Context) : Context =
    if ctx.Config.ExperimentalBetterPatterns then
        BetterPatterns.genClauseBetter isLastItem node ctx
    else
        genClauseLegacy isLastItem node ctx

let genClauseLegacy (isLastItem: bool) (node: MatchClauseNode) : Context -> Context =
    let genBar =
        match node.Bar with
        | Some barNode -> genSingleTextNodeWithSpaceSuffix sepSpace barNode
        | None -> sepBar

    // A multiline guard puts `->` and the body on lines of their own.
    let genArrowAndBody (isMultilineGuard: bool) (ctx: Context) : Context =
        if isMultilineGuard then
            indentSepNlnUnindent (genSingleTextNode node.Arrow +> sepNln +> genExpr node.BodyExpr) ctx
        else

        let genKeepIndentInBranch: Context -> Context =
            let long: Context -> Context =
                let startNode: Node =
                    match node.Bar with
                    | None -> Pattern.Node node.Pattern
                    | Some bar -> bar

                let genKeptBranch: Context -> Context =
                    genKeepIdentMatchClause startNode node.BodyExpr

                match node.WhenExpr with
                | Some(whenNode, _) when
                    whenNode.HasContentBefore
                    && startNode.Range.StartColumn = (Expr.Node node.BodyExpr).Range.StartColumn
                    ->
                    // | Some x
                    //     // trivia
                    //     when x.IsEmpty ->
                    //
                    // body    on the column of `|`, out of the level genAfterPattern added
                    unindent +> genKeptBranch +> indent
                | _ -> genKeptBranch

            expressionFitsOnRestOfLine (sepSpace +> genExpr node.BodyExpr) long

        let sepArrow: Context -> Context =
            if not node.Arrow.HasContentBefore then
                genSingleTextNodeWithSpaceSuffix sepSpace node.Arrow
            else
                // In the weird case where the arrow has content before it and there is no multiline whenExpr,
                // we need to ensure a space was written before the arrow to avoid offset errors.
                // See https://github.com/fsprojects/fantomas/issues/2888
                !- $" %s{node.Arrow.Text} " |> genNode node.Arrow

        (sepArrow
         +> ifElse
             (ctx.Config.ExperimentalKeepIndentInBranch
              && isLastItem
              && not (isStroustrupStyleExpr ctx.Config node.BodyExpr))
             genKeepIndentInBranch
             (autoIndentAndNlnIfExpressionExceedsPageWidthUnlessStroustrup genExpr node.BodyExpr))
            ctx

    // The trivia before `when` is written by genAfterPattern, before this measures the guard.
    let genGuardArrowAndBody (whenNode: SingleTextNode) (guard: Expr) : Context -> Context =
        leadingExpressionIsMultiline
            (genSingleTextNodeText whenNode
             +> leaveNode whenNode
             +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genExpr guard)
             +> sepSpace)
            genArrowAndBody

    let genAfterPattern: Context -> Context =
        match node.WhenExpr with
        | None -> sepSpace +> genArrowAndBody false
        | Some(whenNode, guard) when whenNode.HasContentBefore ->
            // | a
            //     // trivia
            //     when a -> 1    one level in: on the column of `|`, `when` ends the clause
            indentWithoutBody (enterNode whenNode +> genGuardArrowAndBody whenNode guard)
        | Some(whenNode, guard) -> sepSpace +> enterNode whenNode +> genGuardArrowAndBody whenNode guard

    let genPatAndBody ctx =
        if not (isStroustrupStyleExpr ctx.Config node.BodyExpr) then
            (genPatInClause node.Pattern +> genAfterPattern) ctx
        else

        // The column is taken after the bar, so a stroustrup closing bracket lands strictly right of
        // it. On the bar's own column the `|` of the next clause no longer parses, and giving only
        // the last clause the bar's column would leave two columns in one match. See #2990.
        let startColumn = ctx.Column
        (genPatInClause node.Pattern +> atIndentLevel false startColumn genAfterPattern) ctx

    genBar +> genPatAndBody |> genNode node

/// The layout shared by `match expr with` and `if expr then`: one line when it fits, otherwise the inner
/// expression goes on its own indented lines. `genStart` writes the start keyword and whatever follows it.
let genControlExpressionStart
    (enterStart: Context -> Context)
    (genStart: Context -> Context)
    (genInnerExpr: Context -> Context)
    (endKeyword: SingleTextNode)
    : Context -> Context
    =
    let genEnd: Context -> Context =
        enterNode endKeyword +> genSingleTextNodeText endKeyword

    let shortIfExpr: Context -> Context =
        genStart
        +> sepNlnWhenWriteBeforeNewlineNotEmptyOr sepSpace
        +> genInnerExpr
        +> sepSpace
        +> genEnd

    let longIfExpr: Context -> Context =
        genStart
        +> indentSepNlnUnindent genInnerExpr
        +> sepNlnUnlessLastEventIsNewline
        +> genEnd

    // A code comment before the start keyword should not make the expression long.
    enterStart
    +> expressionFitsOnRestOfLine shortIfExpr longIfExpr
    +> leaveNode endKeyword

/// `else if` is written as one piece, so no trivia can stay between the two keywords. Split what the
/// keywords carry into the trivia written after `else if` and the trivia written before the condition.
let splitElseIfTrivia (elseNode: SingleTextNode) (ifNode: SingleTextNode) : TriviaNode list * TriviaNode list =
    let isBeforeCondition (trivia: TriviaNode) : bool =
        match trivia.Content with
        | CommentOnSingleLine _
        | Newline -> true
        | _ -> false

    let bySourcePosition (trivia: TriviaNode list) : TriviaNode list =
        trivia
        |> List.sortBy (fun triviaNode -> triviaNode.Range.StartLine, triviaNode.Range.StartColumn)

    let beforeIf: TriviaNode list = List.ofSeq ifNode.ContentBefore

    let afterKeywords: TriviaNode list =
        bySourcePosition
            [
                yield! elseNode.ContentAfter
                yield! List.filter (isBeforeCondition >> not) beforeIf
                yield! ifNode.ContentAfter
            ]

    // Only one line comment fits after `else if`. A second one moves to its own line before the condition.
    let _, kept, moved =
        ((false, [], []), afterKeywords)
        ||> List.fold (fun (afterLineComment, kept, moved) trivia ->
            match trivia.Content with
            | LineCommentAfterSourceCode comment when afterLineComment ->
                afterLineComment, kept, TriviaNode(CommentOnSingleLine comment, trivia.Range) :: moved
            | LineCommentAfterSourceCode _ -> true, trivia :: kept, moved
            | _ -> false, trivia :: kept, moved
        )

    let beforeCondition: TriviaNode list =
        bySourcePosition (List.filter isBeforeCondition beforeIf @ moved)

    List.rev kept, beforeCondition

let genIfStart (ifKeyword: IfKeywordNode) (condition: Expr) (thenKeyword: SingleTextNode) : Context -> Context =
    match ifKeyword with
    | IfKeywordNode.SingleWord ifNode ->
        genControlExpressionStart
            (enterNode ifNode)
            (genSingleTextNodeText ifNode +> leaveNode ifNode)
            (genExpr condition)
            thenKeyword
    | IfKeywordNode.ElseIf(elseNode, ifNode) ->

    let afterKeywords, beforeCondition = splitElseIfTrivia elseNode ifNode

    genControlExpressionStart
        (enterNode elseNode)
        (genSingleTextNodeText elseNode
         +> sepSpace
         +> genSingleTextNodeText ifNode
         +> col sepNone afterKeywords (genTrivia ifNode))
        (col sepNone beforeCondition (genTrivia (Expr.Node condition))
         +> genExpr condition)
        thenKeyword

// Caller of this function is responsible for genNode!
let genMultilineInfixExpr (node: ExprInfixAppNode) =
    let genLhs (ctx: Context) : Context =
        let lhs: Expr = node.LeftHandSide

        if not (isOpenEndedExpression lhs) then
            genExpr lhs ctx
        else

        // Only the output tells where the body landed,
        // so print the expression, and roll back when it needs parentheses after all.
        let backupPoint: EventNode = ctx.WriterEvents.CreateBackupPoint()
        let ctxAfterLhs: Context = genExpr lhs ctx

        let indentOfLastBody: int option =
            match tryIndentOfLastBody ctxAfterLhs with
            | None when
                isIfThenElse lhs
                && ctxAfterLhs.WriterModel.LineCount > ctx.WriterModel.LineCount
                ->
                // if a then b
                // elif c then d
                // else e // `e` is on the line of its keyword, and still only five columns in
                Some "else ".Length
            | indentOfBody -> indentOfBody

        match indentOfLastBody with
        | Some indentOfBody when indentOfBody <= node.Operator.Text.Length + 1 ->
            // An operator can start up to its own length plus one to the left of a block and still
            // belong to it. So with a body one small indent in, the operator joins that body:
            //
            // fun x ->
            //   f x
            // |> g // parsed as `fun x -> (f x |> g)`
            ctx.WriterEvents.RollbackTo(backupPoint)
            genExpr (wrapInParentheses lhs) ctx
        | _ -> ctxAfterLhs

    atCurrentColumn (
        genLhs
        +> sepNlnUnlessLastEventIsNewline
        +> genSingleTextNode node.Operator
        +> sepNlnWhenWriteBeforeNewlineNotEmpty
        +> sepSpace
        +> genExprInMultilineInfixExpr node.RightHandSide
    )

let genExprInMultilineInfixExpr (e: Expr) =
    match e with
    | Expr.CompExprBody node ->
        // See https://github.com/fsprojects/fantomas/issues/1461
        // If there are bindings, it is safer to include the `in` keyword artificially.

        let hasBindings =
            node.Statements
            |> List.exists (
                function
                | ComputationExpressionStatement.BindingStatement _ -> true
                | _ -> false
            )

        if not hasBindings then
            genExpr e
        else

        // The nodes rebuilt below are printed instead of the originals, so they need their trivia.
        // See https://github.com/fsprojects/fantomas/issues/3522
        let copyTrivia (source: Node) (target: Node) : unit =
            Seq.iter target.AddBefore source.ContentBefore
            Seq.iter target.AddAfter source.ContentAfter

        let statements =
            node.Statements
            |> List.map (fun statement ->
                match statement with
                | ComputationExpressionStatement.OtherStatement _ -> statement
                | ComputationExpressionStatement.BindingStatement bindingNode ->

                let inKeyword = Some(SingleTextNode("in", bindingNode.Range.EndRange))

                let updatedBindingNode =
                    BindingNode(
                        bindingNode.XmlDoc,
                        bindingNode.Attributes,
                        bindingNode.LeadingKeyword,
                        bindingNode.IsMutable,
                        bindingNode.Inline,
                        bindingNode.Accessibility,
                        bindingNode.FunctionName,
                        bindingNode.GenericTypeParameters,
                        bindingNode.Parameters,
                        bindingNode.ReturnType,
                        bindingNode.Equals,
                        bindingNode.Expr,
                        inKeyword,
                        bindingNode.Range
                    )

                copyTrivia bindingNode updatedBindingNode
                ComputationExpressionStatement.BindingStatement updatedBindingNode
            )

        let compExprBodyNode = ExprCompExprBodyNode(statements, node.Range)
        copyTrivia node compExprBodyNode
        atCurrentColumn (genExpr (Expr.CompExprBody compExprBodyNode))
    | Expr.Paren parenNode ->
        match parenNode.Expr with
        | Expr.Match _ as mex ->
            fun ctx ->
                if ctx.Config.MultiLineLambdaClosingNewline then
                    genNode
                        parenNode
                        (genSingleTextNode parenNode.OpeningParen
                         +> indentSepNlnUnindent (genExpr mex)
                         +> sepNlnUnlessLastEventIsNewline
                         +> genSingleTextNode parenNode.ClosingParen)
                        ctx
                else
                    genNode
                        parenNode
                        (genSingleTextNode parenNode.OpeningParen
                         +> atCurrentColumnIndent (genExpr mex)
                         +> genSingleTextNode parenNode.ClosingParen)
                        ctx
        | Expr.InfixApp infixNode ->
            match infixNode.LeftHandSide with
            | Expr.Chain _ -> atCurrentColumnIndent (genExpr e)
            | _ -> genExpr e
        | Expr.Record _ -> atCurrentColumnIndent (genExpr e)
        | _ -> genExpr e
    | Expr.MatchLambda matchLambdaNode ->
        genSingleTextNode matchLambdaNode.Function
        +> indentSepNlnUnindent (genClauses matchLambdaNode.Clauses)
        |> genNode matchLambdaNode
    | Expr.Record _ -> atCurrentColumnIndent (genExpr e)
    | _ -> genExpr e

/// Prints an expression below what is already written, after a blank line and at the current
/// indentation. The counterpart of `indentSepNlnUnindent (genExpr e)`, which goes one level in:
///
/// else
///
/// let c = 1
/// c
///
/// Trivia before the expression takes the place of the blank line.
let genUnindentedBody (e: Expr) : Context -> Context =
    sepNlnUnindentedBody (sepNlnUnlessContentBefore (Expr.Node e) +> genExpr e)

let genKeepIdentIfThenElse (ifKeyword: IfKeywordNode) (elseKeyword: Node) (e: Expr) (ctx: Context) : Context =
    let exprNode = Expr.Node e

    if
        ctx.Config.ExperimentalKeepIndentInBranch
        && (elseKeyword.Range.StartColumn = exprNode.Range.StartColumn
            || ifKeyword.Range.StartColumn = exprNode.Range.StartColumn)
    then
        genUnindentedBody e ctx
    else
        indentSepNlnUnindent (genExpr e) ctx

let genKeepIdentMatchClause (startNode: Node) (e: Expr) ctx =
    let exprNode = Expr.Node e

    if
        ctx.Config.ExperimentalKeepIndentInBranch
        && startNode.Range.StartColumn = exprNode.Range.StartColumn
    then
        genUnindentedBody e ctx
    else
        indentSepNlnUnindent (genExpr e) ctx

let colGenericTypeParameters typeParameters =
    let genParameters sep =
        coli
            sep
            typeParameters
            (fun idx t ->
                let leadingSpace =
                    match t with
                    | Type.Var n when idx = 0 && String.startsWithOrdinal "^" n.Text -> sepSpace
                    | _ -> sepNone

                leadingSpace +> genType t
            )

    let long: Context -> Context =
        indentSepNlnUnindent (genParameters (sepCommaFixed +> sepNln)) +> sepNln

    let short = genParameters sepComma

    // Multiline text type params should be unmodified
    match typeParameters with
    | [ Type.StaticConstant(Constant.FromText textNode) ] when textNode.Text.Contains("\n") -> short
    | _ -> expressionFitsOnRestOfLine short long

/// In F#, a closing `>` on a new line is ambiguous with the comparison operator.
/// Formats `identifier< typeParameters >` while ensuring the closing `>` satisfies F#'s offside rule.
let genPrefixApp
    (identifier: Context -> Context)
    (lessThan: SingleTextNode)
    (typeParameters: Type list)
    (spaceInsideBrackets: Context -> Context)
    (greaterThan: SingleTextNode)
    (ctx: Context)
    : Context
    =
    let startColumn: int = ctx.Column

    // Decided once `<` is written, so a comment after it counts as one waiting for a line break.
    let genTypeParameters (ctx: Context) : Context =
        match typeParameters with
        | [ t ] when
            isStroustrupStyleType ctx.Config t
            && not (hasWriteBeforeNewlineContent ctx)
            && not greaterThan.HasContentBefore
            ->
            // convertTo<{|
            //     kind: string
            // |}>    `>` follows `|}` on its line and never starts one, so it needs no padding
            genType t ctx
        | _ ->
            (spaceInsideBrackets
             +> colGenericTypeParameters typeParameters
             +> spaceInsideBrackets
             +> addFixedSpaces (startColumn + 1))
                ctx

    (identifier
     +> genSingleTextNode lessThan
     +> genTypeParameters
     +> genSingleTextNode greaterThan)
        ctx

[<return: Struct>]
let (|EndsWithDualListApp|_|) (config: FormatConfig) (appNode: ExprAppNode) =
    if not (config.ExperimentalElmish || config.IsStroustrupStyle) then
        ValueNone
    else

    let mutable otherArgs = ListCollector<Expr>()

    let rec visit (args: Expr list) =
        match args with
        | [] -> ValueNone
        | [ Expr.ArrayOrList firstList; Expr.ArrayOrList lastList ] -> ValueSome(otherArgs.Close(), firstList, lastList)
        | arg :: args ->

        otherArgs.Add(arg)
        visit args

    visit appNode.Arguments

[<return: Struct>]
let (|EndsWithSingleListApp|_|) (config: FormatConfig) (appNode: ExprAppNode) =
    if not (config.ExperimentalElmish || config.IsStroustrupStyle) then
        ValueNone
    else

    let mutable otherArgs = ListCollector<Expr>()

    let rec visit (args: Expr list) =
        match args with
        | [] -> ValueNone
        | [ Expr.ArrayOrList singleList ] -> ValueSome(otherArgs.Close(), singleList)
        | arg :: args ->

        otherArgs.Add(arg)
        visit args

    visit appNode.Arguments

[<return: Struct>]
let (|EndsWithSingleRecordApp|_|) (config: FormatConfig) (appNode: ExprAppNode) =
    if not config.IsStroustrupStyle then
        ValueNone
    else

    let mutable otherArgs = ListCollector<Expr>()

    let rec visit (args: Expr list) =
        match args with
        | [] -> ValueNone
        | [ Expr.Record _ | Expr.AnonStructRecord _ as singleRecord ] -> ValueSome(otherArgs.Close(), singleRecord)
        | arg :: args ->

        otherArgs.Add(arg)
        visit args

    visit appNode.Arguments

let genAppWithLambda sep (node: ExprAppWithLambdaNode) =
    let short =
        genExpr node.FunctionName
        +> sep
        +> col sepSpace node.Arguments genExpr
        +> onlyIf (List.isNotEmpty node.Arguments) sepSpace
        +> (genSingleTextNode node.OpeningParen
            +> (
                match node.Lambda with
                | Choice1Of2 lambdaNode -> genLambdaWithParen lambdaNode
                | Choice2Of2 matchLambdaNode ->
                    genSingleTextNode matchLambdaNode.Function
                    +> indentSepNlnUnindent (genClauses matchLambdaNode.Clauses)
                    |> genNode matchLambdaNode
            )
            +> sepNlnWhenWriteBeforeNewlineNotEmpty
            +> genSingleTextNode node.ClosingParen)

    let long (ctx: Context) : Context =
        if ctx.Config.MultiLineLambdaClosingNewline then
            let genArguments =
                match node.Arguments with
                | [] ->
                    match node.Lambda with
                    | Choice1Of2 lambdaNode ->
                        // The closing parenthesis takes a line of its own when the lambda spans
                        // several lines, which is what the setting is for. Asking afterwards
                        // rather than assuming matters once the argument can move down: from its
                        // own line the lambda may well fit, and then a `)` below it would be
                        // dangling under a single line. The branch for leading arguments below
                        // asks the same way.
                        leadingExpressionIsMultiline
                            (genSingleTextNode node.OpeningParen +> genLambdaWithParen lambdaNode)
                            (fun isMultiline ->
                                onlyIf
                                    (isMultiline && not (isStroustrupStyleExpr ctx.Config lambdaNode.Expr))
                                    sepNlnUnlessLastEventIsNewline
                                +> genSingleTextNode node.ClosingParen
                            )
                    | Choice2Of2 matchLambdaNode ->
                        genSingleTextNode node.OpeningParen
                        +> indentSepNlnUnindent (
                            genSingleTextNode matchLambdaNode.Function
                            +> sepNln
                            +> genClauses matchLambdaNode.Clauses
                            |> genNode matchLambdaNode
                        )
                        +> sepNlnUnlessLastEventIsNewline
                        +> genSingleTextNode node.ClosingParen
                | es ->
                    col sepNln es genExpr
                    +> sepNln
                    +> (
                        match node.Lambda with
                        | Choice1Of2 lambdaNode ->
                            leadingExpressionIsMultiline
                                (genSingleTextNode node.OpeningParen +> genLambdaWithParen lambdaNode)
                                (fun isMultiline ->
                                    onlyIf
                                        (isMultiline && not (isStroustrupStyleExpr ctx.Config lambdaNode.Expr))
                                        sepNlnUnlessLastEventIsNewline
                                    +> genSingleTextNode node.ClosingParen
                                )
                        | Choice2Of2 matchLambdaNode ->
                            (genSingleTextNode node.OpeningParen
                             +> (genSingleTextNode matchLambdaNode.Function
                                 +> sepNln
                                 +> genClauses matchLambdaNode.Clauses
                                 |> genNode matchLambdaNode)
                             +> sepNlnUnlessLastEventIsNewline
                             +> genSingleTextNode node.ClosingParen)
                    )
                    +> unindent

            // A lone lambda argument is asked the same question as in the branch below, and the
            // same one `genLambdaParenArg` asks for a call reached through a dot: does the
            // opener fit, meaning everything up to the arrow? See the worked example there.
            // Without this, the setting being on was enough to skip the question entirely.
            let openerDoesNotFit: bool =
                match node.Arguments, node.Lambda with
                | [], Choice1Of2 lambdaNode ->
                    futureNlnCheck
                        (genExpr node.FunctionName
                         +> sep
                         +> genSingleTextNode node.OpeningParen
                         +> enterNode lambdaNode
                         +> genSingleTextNode lambdaNode.Fun
                         +> sepSpace
                         +> col sepSpace lambdaNode.Parameters genPat
                         +> sepSpace
                         +> genSingleTextNode lambdaNode.Arrow)
                        ctx
                | _ -> false

            if openerDoesNotFit then
                (genExpr node.FunctionName +> indent +> sepNln +> genArguments +> unindent) ctx
            else
                (genExpr node.FunctionName
                 +> ifElse (List.isEmpty node.Arguments) sep (indent +> sepNln)
                 +> genArguments)
                    ctx
        else
            match node.Lambda with
            | Choice1Of2 lambdaNode ->
                let singleLineTestExpr =
                    genExpr node.FunctionName
                    +> sep
                    +> col sepSpace node.Arguments genExpr
                    +> sep
                    +> genSingleTextNode node.OpeningParen
                    +> enterNode lambdaNode
                    +> genSingleTextNode lambdaNode.Fun
                    +> sepSpace
                    +> col sepSpace lambdaNode.Parameters genPat
                    +> sepSpace
                    +> genSingleTextNode lambdaNode.Arrow

                let singleLine (ctx: Context) =
                    let startColumn = ctx.WriterModel.Indent

                    (genExpr node.FunctionName
                     +> sep
                     +> col sepSpace node.Arguments genExpr
                     +> sep
                     +> genSingleTextNode node.OpeningParen
                     +> genLambdaWithParen lambdaNode
                     +> sepNlnWhenWriteBeforeNewlineNotEmpty
                     +> addFixedSpaces startColumn
                     +> genSingleTextNode node.ClosingParen)
                        ctx

                let multiLine =
                    genExpr node.FunctionName
                    +> indentSepNlnUnindent (fun ctx ->
                        let startColumn = ctx.WriterModel.Indent

                        (col sepNln node.Arguments genExpr
                         +> onlyIfNot (List.isEmpty node.Arguments) sepNln
                         +> genSingleTextNode node.OpeningParen
                         +> genLambdaWithParen lambdaNode
                         +> addFixedSpaces startColumn
                         +> genSingleTextNode node.ClosingParen)
                            ctx
                    )

                if futureNlnCheck singleLineTestExpr ctx then
                    multiLine ctx
                else
                    singleLine ctx

            | Choice2Of2 matchLambdaNode ->
                let singleLineTestExpr =
                    genExpr node.FunctionName
                    +> sep
                    +> col sepSpace node.Arguments genExpr
                    +> genSingleTextNode node.OpeningParen
                    +> enterNode matchLambdaNode
                    +> genSingleTextNode matchLambdaNode.Function

                let singleLine =
                    genExpr node.FunctionName
                    +> sep
                    +> col sepSpace node.Arguments genExpr
                    +> sepSpace
                    +> genSingleTextNode node.OpeningParen
                    +> (genSingleTextNode matchLambdaNode.Function
                        +> indentSepNlnUnindent (genClauses matchLambdaNode.Clauses)
                        |> genNode matchLambdaNode)
                    +> sepNlnWhenWriteBeforeNewlineNotEmpty
                    +> genSingleTextNode node.ClosingParen

                let multiLine =
                    genExpr node.FunctionName
                    +> indentSepNlnUnindent (
                        col sepNln node.Arguments genExpr
                        +> sepNln
                        +> genSingleTextNode node.OpeningParen
                        +> atCurrentColumn (
                            genSingleTextNode matchLambdaNode.Function
                            +> sepNln
                            +> genClauses matchLambdaNode.Clauses
                            |> genNode matchLambdaNode
                        )
                        +> genSingleTextNode node.ClosingParen
                    )

                if futureNlnCheck singleLineTestExpr ctx then
                    multiLine ctx
                else
                    singleLine ctx

    expressionFitsOnRestOfLine short long |> genNode node

let sepSpaceBeforeParenInFuncInvocation (functionExpr: Expr) (argExpr: Expr) ctx =
    // A chain that ends in an index access (`a.A.[0]`) invokes the indexed value —
    // like new-style `xs[0]`, the `(` stays tight regardless of the space-before
    // settings, since a space would read as applying the index to the parens.
    let chainEndsInIndex =
        match functionExpr with
        | Expr.Chain node ->
            match node.Terminal, List.tryLast node.Segments with
            | ChainTerminal.NoTerminal, Some(ChainSegment.DotIndex _) -> true
            | _ -> false
        | _ -> false

    // An empty index written tight against its receiver (`x.G[]`) is index syntax, not an
    // application to an empty list — keep it tight. Adjacency distinguishes it from a real
    // empty-list argument `f []`, which keeps its space.
    let isEmptyIndex =
        match argExpr with
        | Expr.ArrayOrList arrayNode ->
            List.isEmpty arrayNode.Elements
            && RangeHelpers.isAdjacentTo (Expr.Node functionExpr).Range arrayNode.Range
        | _ -> false

    match functionExpr, argExpr with
    | Expr.IndexWithoutDot _, ParenExpr _ -> ctx
    // A type application means the thing being called is not a plain dotted name, so the
    // parenthesis stays tight and neither setting gets a say. This is the half of the
    // fslang-design#648 rule that `isCalledOnPlainDottedName` cannot see: `a.Foo<int>(x)` puts
    // the type application outside the chain, leaving a chain with no terminal call at all.
    // It also covers a generic call with no receiver, `unbox<int>(obj)`.
    | Expr.TypeApp _, ParenExpr _ -> ctx
    | _ when chainEndsInIndex || isEmptyIndex -> ctx
    | Expr.Constant _, _ -> sepSpace ctx
    | ParenExpr _, _ -> sepSpace ctx
    | UppercaseExpr, ParenExpr _ -> onlyIf ctx.Config.SpaceBeforeUppercaseInvocation sepSpace ctx
    | LowercaseExpr, ParenExpr _ -> onlyIf ctx.Config.SpaceBeforeLowercaseInvocation sepSpace ctx
    | Expr.Ident _, Expr.Ident _ -> sepSpace ctx
    | _ -> sepSpace ctx

// end expressions

/// The `as` or the bar between the two patterns.
let genPatMiddle (node: PatLeftMiddleRight) : Context -> Context =
    match node.Middle with
    | Choice1Of2 middle -> genSingleTextNode middle
    | Choice2Of2 text -> !-text

/// `a as b` or `a | b`. In a clause, the two sides of `as` can have different layouts.
let genPatLeftMiddleRight
    (genLeft: Pattern -> Context -> Context)
    (genRight: Pattern -> Context -> Context)
    (node: PatLeftMiddleRight)
    : Context -> Context
    =
    genLeft node.LeftHandSide
    +> sepSpace
    +> genPatMiddle node
    +> sepSpace
    +> genRight node.RightHandSide
    |> genNode node

let genTyparDecl (isFirstTypeParam: bool) (td: TyparDeclNode) =
    genOnelinerAttributes td.Attributes
    +> onlyIf (isFirstTypeParam && String.startsWithOrdinal "^" td.TypeParameter.Text) sepSpace
    +> genSingleTextNode td.TypeParameter
    +> colPre
        sepSpace
        sepSpace
        td.IntersectionConstraints
        (function
        | Choice1Of2 t -> genType t
        | Choice2Of2 amp -> genSingleTextNode amp
        )
    |> genNode td

let genTyparDecls (td: TyparDecls) =
    match td with
    | TyparDecls.PostfixList node ->
        genSingleTextNode node.LessThan
        +> coli sepComma node.Decls (fun i -> genTyparDecl (i = 0))
        +> onlyIf (List.isNotEmpty node.Constraints) (sepSpace +> genTypeConstraints node.Constraints)
        +> genSingleTextNode node.GreaterThan
        |> genNode node
    | TyparDecls.PrefixList node ->
        genSingleTextNode node.OpeningParen
        +> coli sepComma node.Decls (fun i -> genTyparDecl (i = 0))
        +> genSingleTextNode node.ClosingParen
        |> genNode node
    | TyparDecls.SinglePrefix node -> genTyparDecl true node

let genTuplePatLong (node: PatTupleNode) =
    let padUntilAtCurrentColumn ctx =
        addFixedSpaces ctx.WriterModel.AtColumn ctx

    col
        padUntilAtCurrentColumn
        node.Items
        (function
        | Choice1Of2 p -> genPat p
        | Choice2Of2 comma -> genSingleTextNode comma +> sepNln
        )

let genTuplePat (node: PatTupleNode) =
    let short =
        col
            sepNone
            node.Items
            (function
            | Choice1Of2 p -> genPat p
            | Choice2Of2 comma -> genSingleTextNode comma +> addSpaceIfSpaceAfterComma
            )

    atCurrentColumn (expressionFitsOnRestOfLine short (atCurrentColumn (genTuplePatLong node)))
    |> genNode node

let genNamePatPair (node: NamePatPairNode) (ctx: Context) : Context =
    if ctx.Config.ExperimentalBetterPatterns then
        BetterPatterns.genNamePatPairBetter node ctx
    else
        genNamePatPairLegacy node ctx

let genNamePatPairLegacy (node: NamePatPairNode) : Context -> Context =
    genIdentListNode node.FieldName
    +> sepSpace
    +> genSingleTextNode node.Equals
    +> sepSpace
    +> genPat node.Pattern
    |> genNode node

let genPat (p: Pattern) (ctx: Context) : Context =
    if ctx.Config.ExperimentalBetterPatterns then
        BetterPatterns.genPatBetter p ctx
    else
        genPatLegacy p ctx

/// A `::` chain. `genItem` writes each item. When the chain does not fit on the rest of the line,
/// `sepBeforeOperator` goes before every `::`: `sepNln` puts each `::` at the start of a line, as the `::`
/// expression does, and `sepSpace` keeps the chain on one line.
let genPatListCons
    (genItem: Pattern -> Context -> Context)
    (sepBeforeOperator: Context -> Context)
    (node: PatListConsNode)
    : Context -> Context
    =
    let genChain (sep: Context -> Context) : Context -> Context =
        genItem node.LeadingPattern
        +> col
            sepNone
            node.SubsequentPatterns
            (fun (operator: SingleTextNode, p: Pattern) -> sep +> genSingleTextNode operator +> sepSpace +> genItem p)
        |> genNode node

    expressionFitsOnRestOfLine (genChain sepSpace) (genChain sepBeforeOperator)

let genPatLegacy (p: Pattern) : Context -> Context =
    match p with
    | Pattern.OptionalVal n -> genSingleTextNode n
    | Pattern.Or node
    | Pattern.As node -> genPatLeftMiddleRight genPat genPat node
    | Pattern.Ands node ->
        let short = col (!-" & ") node.Patterns genPat

        let long =
            match node.Patterns with
            | [] -> sepNone
            | head :: rest ->

            genPat head
            +> indentSepNlnUnindent (col sepNln rest (fun p -> !-"& " +> genPat p))

        expressionFitsOnRestOfLine short long |> genNode node
    | Pattern.Null node
    | Pattern.Wild node -> genSingleTextNode node
    | Pattern.Parameter node ->
        genOnelinerAttributes node.Attributes
        +> genPat node.Pattern
        +> optSingle
            (fun t ->
                sepColon
                +> autoIndentAndNlnIfExpressionExceedsPageWidth (atCurrentColumnIndent (genType t))
            )
            node.Type
        |> genNode node
    | Pattern.NamedParenStarIdent node ->
        genAccessOpt node.Accessibility
        +> genSingleTextNode node.OpeningParen
        +> sepSpace
        +> genSingleTextNode node.Name
        +> sepSpace
        +> genSingleTextNode node.ClosingParen
        |> genNode node
    | Pattern.Named node -> genAccessOpt node.Accessibility +> genSingleTextNode node.Name |> genNode node
    | Pattern.ListCons node -> genPatListCons genPat sepSpace node
    | Pattern.NamePatPairs node ->

        let pats =
            expressionFitsOnRestOfLine
                (atCurrentColumn (col sepSemi node.Pairs genNamePatPair))
                (atCurrentColumn (col sepNln node.Pairs genNamePatPair))

        genIdentListNode node.Identifier
        +> optSingle genTyparDecls node.TyparDecls
        +> addSpaceBeforeParenInPattern node.Identifier
        +> genSingleTextNode node.OpeningParen
        +> autoIndentAndNlnIfExpressionExceedsPageWidth (
            sepNlnWhenWriteBeforeNewlineNotEmpty
            +> pats
            +> sepNlnWhenWriteBeforeNewlineNotEmpty
        )
        +> genSingleTextNode node.ClosingParen
        |> genNode node

    | Pattern.LongIdent node ->
        let genName =
            genAccessOpt node.Accessibility
            +> genIdentListNode node.Identifier
            +> optSingle genTyparDecls node.TyparDecls

        let genParameters =
            match node.Parameters with
            | [] -> sepNone
            | [ Pattern.Paren _ | Pattern.Unit _ as parameter ] ->
                addSpaceBeforeParenInPattern node.Identifier +> genPat parameter
            | ps -> sepSpace +> atCurrentColumn (col sepSpace ps genPat)

        genName +> genParameters |> genNode node
    | Pattern.Unit n -> genUnit n
    | Pattern.Paren node ->
        genSingleTextNode node.OpeningParen
        +> genPat node.Pattern
        +> genSingleTextNode node.ClosingParen
        |> genNode node
    | Pattern.Tuple node -> genTuplePat node
    | Pattern.StructTuple node ->
        !-"struct "
        +> sepOpenT
        +> atCurrentColumn (colAutoNlnSkip0 sepComma node.Patterns genPat)
        +> sepCloseT
        |> genNode node
    | Pattern.ArrayOrList node ->
        let genPats =
            let short = colAutoNlnSkip0 sepSemi node.Patterns genPat

            let long (ctx: Context) =
                match node.Patterns with
                | [ Pattern.Or _ ] ->
                    let column = ctx.Column + 1
                    atIndentLevel false column (col sepNln node.Patterns genPatInClause) ctx
                // An item of the list is not the pattern of a clause, so its closer has no bar to keep off.
                | _ ->
                    col
                        sepNln
                        node.Patterns
                        (fun (p: Pattern) ->
                            ifElseCtx
                                (fun (ctx: Context) -> ctx.Config.ExperimentalBetterPatterns)
                                (BetterPatterns.genPatBetter p)
                                (genPatInClause p)
                        )
                        ctx

            expressionFitsOnRestOfLine short long

        ifElse
            node.Patterns.IsEmpty
            (genSingleTextNode node.OpenToken +> genSingleTextNode node.CloseToken)
            (genSingleTextNode node.OpenToken
             +> addSpaceIfSpaceAroundDelimiter
             +> atCurrentColumn genPats
             +> addSpaceIfSpaceAroundDelimiter
             +> genSingleTextNode node.CloseToken)
        |> genNode node
    | Pattern.Record node ->
        let smallRecordExpr =
            genSingleTextNode node.OpeningNode
            +> addSpaceIfSpaceAroundDelimiter
            +> col sepSemi node.Fields genNamePatPair
            +> addSpaceIfSpaceAroundDelimiter
            +> genSingleTextNode node.ClosingNode

        let multilineRecordExpr =
            genSingleTextNode node.OpeningNode
            +> addSpaceIfSpaceAroundDelimiter
            +> atCurrentColumn (col sepNln node.Fields genNamePatPair)
            +> addSpaceIfSpaceAroundDelimiter
            +> genSingleTextNode node.ClosingNode

        let multilineRecordExprAlignBrackets =
            genSingleTextNode node.OpeningNode
            +> indent
            +> sepNln
            +> atCurrentColumn (col sepNln node.Fields genNamePatPair)
            +> unindentWithTriviaAwareness
            +> sepNlnUnlessLastEventIsNewline
            +> genSingleTextNode node.ClosingNode
            |> atCurrentColumnIndent

        let multilineExpressionIfAlignBrackets =
            ifAlignOrStroustrupBrackets multilineRecordExprAlignBrackets multilineRecordExpr

        fun ctx ->
            let size = getRecordSize ctx node.Fields
            genNode node (isSmallExpression size smallRecordExpr multilineExpressionIfAlignBrackets) ctx
    | Pattern.Const c -> genConstant c
    | Pattern.IsInst node -> genSingleTextNode node.Token +> sepSpace +> genType node.Type |> genNode node
    | Pattern.QuoteExpr node -> genQuoteExpr node

let genPatInClause (pat: Pattern) (ctx: Context) : Context =
    if ctx.Config.ExperimentalBetterPatterns then
        BetterPatterns.genPatInClauseBetter pat ctx
    else
        genPatInClauseLegacy pat ctx

let genPatInClauseLegacy (pat: Pattern) : Context -> Context =
    match pat with
    | Pattern.Or node ->
        let genBar: Context -> Context =
            match node.Middle with
            | Choice1Of2 barNode -> genSingleTextNode barNode +> sepSpace
            | Choice2Of2 _ -> sepBar

        genPatInClauseLegacy node.LeftHandSide
        +> sepNln
        +> genBar
        +> genPatInClauseLegacy node.RightHandSide
    | Pattern.As node -> genPatLeftMiddleRight genPatInClauseLegacy genPatLegacy node
    | p -> atCurrentColumn (genPatLegacy p)

module BetterPatterns =
    /// How `fsharp_experimental_better_patterns` lays out a clause. What it does not cover yet is left to
    /// `genClauseLegacy`.
    let genClauseBetter (isLastItem: bool) (node: MatchClauseNode) (ctx: Context) : Context =
        let isCovered: bool =
            node.WhenExpr.IsNone
            && not node.Arrow.HasContentBefore
            && not (isStroustrupStyleExpr ctx.Config node.BodyExpr)
            && not (ctx.Config.ExperimentalKeepIndentInBranch && isLastItem)

        if not isCovered then
            genClauseLegacy isLastItem node ctx
        else

        let genBar: Context -> Context =
            match node.Bar with
            | None -> sepBar
            | Some barNode -> genSingleTextNodeWithSpaceSuffix sepSpace barNode

        (genBar
         +> leadingExpressionIsMultiline
             (genPatInClauseBetter node.Pattern)
             (fun patternIsMultiline ->
                 if not patternIsMultiline then
                     sepSpace
                     +> genSingleTextNodeWithSpaceSuffix sepSpace node.Arrow
                     +> autoIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.BodyExpr)
                 // After a multiline pattern the body goes on a line of its own, however short it is, as it
                 // does after the multiline signature of a binding. The arrow follows the `=` of that binding:
                 // with `fsharp_align_function_signature_to_indentation` it gets a line of its own, on the
                 // column of the body.
                 elif ctx.Config.AlignFunctionSignatureToIndentation then
                     indentSepNlnUnindent (genSingleTextNode node.Arrow +> sepNln +> genExpr node.BodyExpr)
                 else
                     sepSpace
                     +> genSingleTextNodeWithSpaceSuffix sepSpace node.Arrow
                     +> indentSepNlnUnindent (genExpr node.BodyExpr)
             )
         |> genNode node)
            ctx

    /// a as
    ///     someLongAlias
    let genPatAfterAs (p: Pattern) : Context -> Context =
        autoIndentAndNlnIfExpressionExceedsPageWidth (genPatBetter p)

    /// Indents `f` one level more after the bar of a clause when `indent_size` is 2, where `f` indents itself once already.
    /// Both levels go before any trivia on the opening bracket, or the first item starts on the column of the closer:
    /// | Some(
    ///     // trivia
    ///     a // <- two levels in from the bar
    ///   ) ->
    let indentPatInClause (f: Context -> Context) (ctx: Context) : Context =
        if ctx.Config.IndentSize <> 2 then
            f ctx
        else
            (indentWithTriviaAwareness +> f +> unindentWithTriviaAwareness) ctx

    /// Measure the first item from the column where it lands, even when trivia wrote the newline.
    let genPatItemsOnOwnLines (items: Context -> Context) : Context -> Context =
        indentSepNlnUnindent (atIndentAfterNewline +> items)

    /// The items of a pattern after the bar of a clause go one indent level in from the bar, or two
    /// with an indent of 2.
    /// | Some(
    ///     a
    let genPatItemsOnOwnLinesInClause (items: Context -> Context) : Context -> Context =
        indentPatInClause (genPatItemsOnOwnLines items)

    /// The closing bracket, brace or parenthesis of a pattern whose items are on lines of their own.
    /// Some(
    ///     a
    /// )
    let genPatClosingBracket (closingBracket: SingleTextNode) : Context -> Context =
        sepNlnUnlessLastEventIsNewline +> genSingleTextNode closingBracket

    /// `genPatClosingBracket` for a pattern after the bar of a clause. The bracket goes where the pattern starts, because
    /// on the column of the bar it would end the clause. The lines that trivia of the bracket begins start there too, or
    /// the bracket, or an `as` behind that trivia, would still end up on the column of the bar.
    /// | {
    ///     A = a
    ///   // trivia
    ///   } ->
    let genPatClosingBracketInClause (closingBracket: SingleTextNode) (ctx: Context) : Context =
        let barColumn: int = max ctx.WriterModel.Indent ctx.WriterModel.AtColumn
        onNewLineAtColumn (barColumn + 2) (genSingleTextNode closingBracket) ctx

    /// How `fsharp_experimental_better_patterns` lays out a field and its pattern. With Stroustrup brackets
    /// the fields of a record go one indent level in from the field that holds it:
    /// field = {
    ///     A = a
    /// }
    let genNamePatPairBetter (node: NamePatPairNode) (ctx: Context) : Context =
        match node.Pattern with
        | StroustrupRecordPattern ctx recordNode ->
            let long: Context -> Context =
                genSingleTextNode recordNode.OpeningNode
                +> indentSepNlnUnindent (col sepNln recordNode.Fields genNamePatPairBetter)
                +> genPatClosingBracket recordNode.ClosingNode
                |> genNode recordNode

            (genIdentListNode node.FieldName
             +> sepSpace
             +> genSingleTextNode node.Equals
             +> sepSpace
             +> expressionFitsOnRestOfLine (genPatBetter node.Pattern) long
             |> genNode node)
                ctx
        | _ -> genNamePatPairLegacy node ctx

    /// How `fsharp_experimental_better_patterns` lays out a pattern. What it does not cover yet is left
    /// to `genPatLegacy`.
    let genPatBetter (p: Pattern) : Context -> Context =
        match p with
        | Pattern.NamePatPairs node -> genPatNamePatPairsBetter indentSepNlnUnindent genPatClosingBracket node
        | Pattern.LongIdent node -> genPatLongIdentBetter indentSepNlnUnindent genPatClosingBracket node
        // Some(
        //     a
        //     :: rest
        // )
        | Pattern.ListCons node -> genPatListCons genPatBetter sepNln node
        | Pattern.As node -> genPatLeftMiddleRight genPatBetter genPatAfterAs node
        // A pattern in parentheses on its own:
        // (Some(
        //     a
        // ))
        | Pattern.Paren node ->
            genSingleTextNode node.OpeningParen
            +> genPatBetter node.Pattern
            +> genSingleTextNode node.ClosingParen
            |> genNode node
        | Pattern.ArrayOrList node when not node.Patterns.IsEmpty ->
            fun (ctx: Context) ->
                match ctx.Config.MultilineBracketStyle with
                // [ a
                //   b ]
                | Cramped -> genPatLegacy p ctx
                // Under Stroustrup, `genPatLongIdentBetter` writes `Some [` itself.
                // For `field = [` and `stops as [` in an argument, the caller leaves us beside `=` or `as`.
                | Aligned
                | Stroustrup ->

                let short: Context -> Context =
                    genSingleTextNode node.OpenToken
                    +> addSpaceIfSpaceAroundDelimiter
                    +> col sepSemi node.Patterns genPatBetter
                    +> addSpaceIfSpaceAroundDelimiter
                    +> genSingleTextNode node.CloseToken

                // [
                //     // trivia
                //     a  // <- measure from here even when trivia wrote the newline
                //     b
                // ]
                let long: Context -> Context =
                    genSingleTextNode node.OpenToken
                    +> indentSepNlnUnindent (atIndentAfterNewline +> col sepNln node.Patterns genPatBetter)
                    +> genPatClosingBracket node.CloseToken

                (expressionFitsOnRestOfLine short long |> genNode node) ctx
        | _ -> genPatLegacy p

    /// A list or array pattern with items, when `fsharp_multiline_bracket_style` is Stroustrup. A comment,
    /// directive or blank line above the bracket takes it off the line it would open on, so then it is laid
    /// out as with aligned brackets. So does a line comment still waiting on that line, `Some( // comment`. It
    /// is found in `ctx`, so match in the context right before the bracket, or check the token before the bracket
    /// yourself, as `genPatNamePatPairsBetter` does for `=`.
    [<return: Struct>]
    let (|StroustrupListPattern|_|) (ctx: Context) (p: Pattern) : PatArrayOrListNode voption =
        match p with
        | Pattern.ArrayOrList listNode when
            ctx.Config.IsStroustrupStyle
            && not listNode.Patterns.IsEmpty
            && not listNode.HasContentBefore
            && not (hasWriteBeforeNewlineContent ctx)
            ->
            ValueSome listNode
        | _ -> ValueNone

    /// A record pattern, when `fsharp_multiline_bracket_style` is Stroustrup. A comment, directive or blank
    /// line above the brace, or a line comment before it, takes it off the line it would open on, as it does for
    /// `StroustrupListPattern`.
    [<return: Struct>]
    let (|StroustrupRecordPattern|_|) (ctx: Context) (p: Pattern) : PatRecordNode voption =
        match p with
        | Pattern.Record recordNode when
            ctx.Config.IsStroustrupStyle
            && not recordNode.HasContentBefore
            && not (hasWriteBeforeNewlineContent ctx)
            ->
            ValueSome recordNode
        | _ -> ValueNone

    /// The pattern inside parentheses, when no trivia sits between it and the `)`. Only then can the closer of a
    /// Stroustrup list or record share a line with the `)`, as `])` or `})`. This one does not match:
    /// Some(
    ///     [
    ///         a
    ///     ]
    ///     // trivia
    /// )
    [<return: Struct>]
    let (|ParenPatternWithoutTrailingTrivia|_|) (node: PatParenNode) : Pattern voption =
        // Trivia under a `]` or `}` can belong to that token instead of to the whole pattern.
        let closeTokenHasTrivia: bool =
            match node.Pattern with
            | Pattern.ArrayOrList listNode -> listNode.CloseToken.HasContentAfter
            | Pattern.Record recordNode -> recordNode.ClosingNode.HasContentAfter
            | _ -> false

        if
            closeTokenHasTrivia
            || (Pattern.Node node.Pattern).HasContentAfter
            || node.ClosingParen.HasContentBefore
        then
            ValueNone
        else
            ValueSome node.Pattern

    /// A pattern that does not fit behind the `=` of its field goes on the next line, one indent level in,
    /// as the value of a named argument does. With Stroustrup brackets a list or record opens behind the `=`.
    /// The fields of a record pattern cannot break after their `=`, so they keep `genNamePatPairBetter`.
    /// Where the lines go differs after the bar of a clause, so the caller passes `genItemsOnOwnLines` and
    /// `genClosingBracket`.
    let genPatNamePatPairsBetter
        (genItemsOnOwnLines: (Context -> Context) -> Context -> Context)
        (genClosingBracket: SingleTextNode -> Context -> Context)
        (node: PatNamePatPairsNode)
        : Context -> Context
        =
        let genPair (pair: NamePatPairNode) (ctx: Context) : Context =
            match pair.Pattern with
            // field = [      field = {
            //     a              A = a
            // ]              }
            // A comment behind the `=`, line or block, leaves the bracket to the branch below:
            // field = // comment
            //     {
            //         A = a
            //     }
            | StroustrupListPattern ctx _
            | StroustrupRecordPattern ctx _ when not pair.Equals.HasContentAfter -> genNamePatPairBetter pair ctx
            | p ->

            (genIdentListNode pair.FieldName
             +> sepSpace
             +> genSingleTextNode pair.Equals
             +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genPatBetter p)
             |> genNode pair)
                ctx

        let short: Context -> Context =
            col sepSemi node.Pairs genPair +> genSingleTextNode node.ClosingParen

        let long: Context -> Context =
            genItemsOnOwnLines (col sepNln node.Pairs genPair)
            +> genClosingBracket node.ClosingParen

        genIdentListNode node.Identifier
        +> optSingle genTyparDecls node.TyparDecls
        +> addSpaceBeforeParenInPattern node.Identifier
        +> genSingleTextNode node.OpeningParen
        +> expressionFitsOnRestOfLine short long
        |> genNode node

    /// An aligned or Stroustrup record. At the top of a clause the bar determines where the fields
    /// and closing brace go. In an argument the closing brace lines up with the start of the argument.
    let genPatRecordBetter
        (genItemsOnOwnLines: (Context -> Context) -> Context -> Context)
        (genClosingBracket: SingleTextNode -> Context -> Context)
        (node: PatRecordNode)
        (ctx: Context)
        : Context
        =
        let short: Context -> Context =
            genSingleTextNode node.OpeningNode
            +> addSpaceIfSpaceAroundDelimiter
            +> col sepSemi node.Fields genNamePatPairBetter
            +> addSpaceIfSpaceAroundDelimiter
            +> genSingleTextNode node.ClosingNode

        let long: Context -> Context =
            genSingleTextNode node.OpeningNode
            +> genItemsOnOwnLines (col sepNln node.Fields genNamePatPairBetter)
            +> genClosingBracket node.ClosingNode

        // `genNode` stays outside: a comment under a short record does not make it a long one.
        (isSmallExpression (getRecordSize ctx node.Fields) short long |> genNode node) ctx

    /// A single argument in parentheses, `Some(…)`, breaks after the opening parenthesis, as the argument
    /// of an application does. A Stroustrup list or record, in parentheses or not, opens on the line of the name instead:
    /// Some [      Some([      Some {        Some({
    ///     a           a           A = a         A = a
    /// ]           ])          }             })
    /// A tuple in parentheses puts one item per line, as the arguments of a method call do. Curried arguments go on
    /// lines of their own. Where the lines go differs after the bar of a clause, so the caller passes
    /// `genItemsOnOwnLines` and `genClosingBracket`.
    let genPatLongIdentBetter
        (genItemsOnOwnLines: (Context -> Context) -> Context -> Context)
        (genClosingBracket: SingleTextNode -> Context -> Context)
        (node: PatLongIdentNode)
        (ctx: Context)
        : Context
        =
        let genListStroustrup (listNode: PatArrayOrListNode) : Context -> Context =
            genSingleTextNode listNode.OpenToken
            +> genItemsOnOwnLines (col sepNln listNode.Patterns genPatBetter)
            +> genClosingBracket listNode.CloseToken
            |> genNode listNode

        let genRecordStroustrup (recordNode: PatRecordNode) : Context -> Context =
            genSingleTextNode recordNode.OpeningNode
            +> genItemsOnOwnLines (col sepNln recordNode.Fields genNamePatPairBetter)
            +> genClosingBracket recordNode.ClosingNode
            |> genNode recordNode

        match node.Parameters with
        | []
        | [ Pattern.Unit _ ] -> genPatLegacy (Pattern.LongIdent node) ctx
        | [ Pattern.Paren parenNode ] ->
            let genPatAfterAsInArgument (p: Pattern) (ctx: Context) : Context =
                match p with
                | StroustrupListPattern ctx _ ->
                    // Some(
                    //     stops as [
                    //         departure
                    //         arrival
                    //     ]
                    // )
                    genPatBetter p ctx
                | StroustrupRecordPattern ctx recordNode ->
                    // Some(
                    //     trip as {
                    //         Origin = origin
                    //     }
                    // )
                    genPatRecordBetter genPatItemsOnOwnLines genPatClosingBracket recordNode ctx
                | _ -> genPatAfterAs p ctx

            let genArgument (sepAfterComma: Context -> Context) : Context -> Context =
                match parenNode.Pattern with
                | Pattern.As node -> genPatLeftMiddleRight genPatBetter genPatAfterAsInArgument node
                | Pattern.Tuple tupleNode ->
                    col
                        sepNone
                        tupleNode.Items
                        (fun (item: Choice<Pattern, SingleTextNode>) ->
                            match item with
                            | Choice1Of2 p -> genPatBetter p
                            | Choice2Of2 comma -> genSingleTextNode comma +> sepAfterComma
                        )
                    |> genNode tupleNode
                | p -> genPatBetter p

            let short: Context -> Context =
                genArgument addSpaceIfSpaceAfterComma
                +> genSingleTextNode parenNode.ClosingParen

            let long (ctx: Context) : Context =
                match parenNode with
                | ParenPatternWithoutTrailingTrivia(StroustrupListPattern ctx listNode) ->
                    (genListStroustrup listNode +> genSingleTextNode parenNode.ClosingParen) ctx
                | ParenPatternWithoutTrailingTrivia(StroustrupRecordPattern ctx recordNode) ->
                    (genRecordStroustrup recordNode +> genSingleTextNode parenNode.ClosingParen) ctx
                | _ ->

                (genItemsOnOwnLines (genArgument sepNln)
                 +> genClosingBracket parenNode.ClosingParen)
                    ctx

            (genAccessOpt node.Accessibility
             +> genIdentListNode node.Identifier
             +> optSingle genTyparDecls node.TyparDecls
             +> addSpaceBeforeParenInPattern node.Identifier
             +> (genSingleTextNode parenNode.OpeningParen
                 +> expressionFitsOnRestOfLine short long
                 |> genNode parenNode)
             |> genNode node)
                ctx
        // Curried arguments that do not fit go on lines of their own, one indent level in, as the arguments
        // of an application do.
        | parameters ->
            let short: Context -> Context = sepSpace +> col sepSpace parameters genPatBetter

            let long (ctx: Context) : Context =
                match parameters with
                | [ StroustrupListPattern ctx listNode ] -> (sepSpace +> genListStroustrup listNode) ctx
                | [ StroustrupRecordPattern ctx recordNode ] -> (sepSpace +> genRecordStroustrup recordNode) ctx
                | _ -> genItemsOnOwnLines (col sepNln parameters genPatBetter) ctx

            (genAccessOpt node.Accessibility
             +> genIdentListNode node.Identifier
             +> optSingle genTyparDecls node.TyparDecls
             +> expressionFitsOnRestOfLine short long
             |> genNode node)
                ctx

    /// How `fsharp_experimental_better_patterns` lays out a pattern after the bar of a clause, or after the bar
    /// of one of its alternatives.
    let genPatInClauseBetter (p: Pattern) (ctx: Context) : Context =
        // A pattern starts two columns right of the bar, after `| `, and its closing bracket goes back there
        // (see `genPatClosingBracketInClause`).
        let rec genPatAfterBar (p: Pattern) : Context -> Context =
            match p with
            | Pattern.NamePatPairs node ->
                genPatNamePatPairsBetter genPatItemsOnOwnLinesInClause genPatClosingBracketInClause node
            | Pattern.LongIdent node ->
                genPatLongIdentBetter genPatItemsOnOwnLinesInClause genPatClosingBracketInClause node
            // | a
            //   :: rest ->
            | Pattern.ListCons node -> genPatListCons genPatAfterBar (sepNln +> sepTwoSpaces) node
            | Pattern.As node ->
                // An item of a tuple or a `::` chain:
                // | a as
                //     someLongAlias,
                //   otherArgument ->
                genPatLeftMiddleRight genPatAfterBar (fun p -> indentPatInClause (genPatAfterAs p)) node
            | Pattern.ArrayOrList node when node.Patterns.IsEmpty ->
                // Trivia inside the brackets puts the closing one on a line of its own, as for a cramped list below.
                atCurrentColumn (genSingleTextNode node.OpenToken +> genSingleTextNode node.CloseToken)
                |> genNode node
            // | [ a
            //     b ] ->
            // Trivia before the closing bracket still puts it on a line of its own, and then the column set here keeps
            // it off the column of the bar:
            // | [ a
            //     b
            //   // trivia
            //   ] ->
            | Pattern.ArrayOrList _ when ctx.Config.MultilineBracketStyle = Cramped -> atCurrentColumn (genPatLegacy p)
            | Pattern.ArrayOrList node ->
                let short: Context -> Context =
                    genSingleTextNode node.OpenToken
                    +> addSpaceIfSpaceAroundDelimiter
                    +> col sepSemi node.Patterns genPatBetter
                    +> addSpaceIfSpaceAroundDelimiter
                    +> genSingleTextNode node.CloseToken

                // | [
                //     a
                //     b
                //   ] ->
                let long: Context -> Context =
                    genSingleTextNode node.OpenToken
                    +> genPatItemsOnOwnLinesInClause (col sepNln node.Patterns genPatBetter)
                    +> genPatClosingBracketInClause node.CloseToken

                expressionFitsOnRestOfLine short long |> genNode node
            // As a cramped list above:
            // | { A = a
            //     B = b } ->
            | Pattern.Record _ when ctx.Config.MultilineBracketStyle = Cramped -> atCurrentColumn (genPatLegacy p)
            // | {
            //     A = a
            //     B = b
            //   } ->
            | Pattern.Record node -> genPatRecordBetter genPatItemsOnOwnLinesInClause genPatClosingBracketInClause node
            // | (
            //     a
            //   ) ->
            | Pattern.Paren node ->
                let short: Context -> Context =
                    genSingleTextNode node.OpeningParen
                    +> genPatBetter node.Pattern
                    +> genSingleTextNode node.ClosingParen

                let long: Context -> Context =
                    genSingleTextNode node.OpeningParen
                    +> genPatItemsOnOwnLinesInClause (genPatBetter node.Pattern)
                    +> genPatClosingBracketInClause node.ClosingParen

                expressionFitsOnRestOfLine short long |> genNode node
            | _ -> genPatBetter p

        match p with
        | Pattern.Or node ->
            let genBar: Context -> Context =
                match node.Middle with
                | Choice1Of2 barNode -> genSingleTextNode barNode +> sepSpace
                | Choice2Of2 _ -> sepBar

            // | [
            //     a
            //   ]
            //   // trivia
            // | b  // <- return to the bar even when trivia ended the previous line
            (genPatInClauseBetter node.LeftHandSide
             +> sepNlnWithTriviaAwareness
             +> genBar
             +> genPatInClauseBetter node.RightHandSide)
                ctx
        | Pattern.As node ->
            let genPatAfterAsInClause (p: Pattern) (ctx: Context) : Context =
                match p with
                | StroustrupListPattern ctx _
                | StroustrupRecordPattern ctx _ ->
                    // | stops as [
                    //     departure
                    //     arrival
                    //   ] ->
                    // | trip as {
                    //     Destination = "London"
                    //   } ->
                    genPatAfterBar p ctx
                | _ -> indentPatInClause (genPatAfterAs p) ctx

            genPatLeftMiddleRight genPatInClauseBetter genPatAfterAsInClause node ctx
        | Pattern.Tuple node ->
            // A tuple that does not fit puts one item per line, each where the first one starts, after `| `,
            // and each laid out as a pattern there.
            let genItems (sepAfterComma: Context -> Context) : Context -> Context =
                col
                    sepNone
                    node.Items
                    (fun (item: Choice<Pattern, SingleTextNode>) ->
                        match item with
                        | Choice1Of2 p -> genPatAfterBar p
                        | Choice2Of2 comma -> genSingleTextNode comma +> sepAfterComma
                    )

            (expressionFitsOnRestOfLine (genItems addSpaceIfSpaceAfterComma) (genItems (sepNln +> sepTwoSpaces))
             |> genNode node)
                ctx
        | _ -> genPatAfterBar p ctx

let genReturnTypeBinding (node: BindingReturnInfoNode option) =
    match node with
    | None -> sepNone
    | Some node ->

    onlyIfCtx (fun ctx -> ctx.Config.SpaceBeforeColon) sepSpace
    +> genSingleTextNode node.Colon
    +> sepSpace
    +> genType node.Type

/// Whether a tuple starts the lines of a type: the type is one, or begins with one. A multiline tuple
/// starts the lines after its first element at the indent rather than indenting them itself, so the
/// code around the type decides where they go.
let rec startsWithTuple (t: Type) : bool =
    match t with
    | Type.Tuple _ -> true
    | Type.Paren node -> startsWithTuple node.Type
    | Type.WithGlobalConstraints node -> startsWithTuple node.Type
    | Type.AppPostfix node -> startsWithTuple node.First
    | Type.Array node -> startsWithTuple node.Type
    | Type.Funs node ->
        match List.tryHead node.Parameters with
        | None -> startsWithTuple node.ReturnType
        | Some(parameter, _) -> startsWithTuple parameter
    | _ -> false

let genBinding (b: BindingNode) (ctx: Context) : Context =
    let spaceBefore, alternativeSyntax =
        let keywords =
            List.map (fun (st: SingleTextNode) -> st.Text) b.LeadingKeyword.Content

        match keywords with
        | [ "member" ]
        | [ "override" ]
        | [ "static"; "member" ]
        | [ "abstract"; "member" ]
        | [ "default" ] -> ctx.Config.SpaceBeforeMember, ctx.Config.AlternativeLongMemberDefinitions
        | _ -> ctx.Config.SpaceBeforeParameter, ctx.Config.AlignFunctionSignatureToIndentation

    // A line of the return type that starts on the column of the `:` ends it. The indent stays the
    // binding's, so a type that indents its own lines lands on a multiple of the indent size. Where
    // a tuple starts the lines of the type, AtColumn keeps them past the `:`.
    let genReturnTypeAfterColon (t: Type) (ctx: Context) : Context =
        if startsWithTuple t then
            atCurrentColumn (genType t) ctx
        elif ctx.Config.IndentSize = 2 then
            // let items
            //   : Dictionary<
            //       string,    a level past `Dictionary`: `: ` is one level wide, so a level past the
            //                  binding would be its column
            //      >
            atCurrentColumnIndent (genType t) ctx
        else
            genType t ctx

    let isRecursiveLetOrUseFunction =
        match b.LeadingKeyword.Content with
        | [ singleText ] -> singleText.Text = "and" || singleText.Text = "and!"
        | _ -> false

    let binding =
        match (b.FunctionName, b.Parameters) with
        | Choice1Of2 functionName, _ :: _ ->
            // An actual function parameters
            let genAttrIsFirstChild =
                onlyIf (not isRecursiveLetOrUseFunction) (genAttributes b.Attributes)

            let genPref =
                if not isRecursiveLetOrUseFunction then
                    genMultipleTextsNode b.LeadingKeyword +> sepSpace
                else

                genMultipleTextsNode b.LeadingKeyword
                +> sepSpace
                +> genOnelinerAttributes b.Attributes

            let afterLetKeyword =
                ifElse b.IsMutable (!-"mutable ") sepNone
                +> genInlineOpt b.Inline
                +> genAccessOpt b.Accessibility

            let genFunctionName =
                genIdentListNode functionName +> optSingle genTyparDecls b.GenericTypeParameters

            let genReturnType isFixed =
                match b.ReturnType with
                | None -> sepNone
                | Some returnTypeNode ->

                onlyIfNot isFixed sepSpace
                +> (genSingleTextNode returnTypeNode.Colon
                    +> sepSpace
                    +> genReturnTypeAfterColon returnTypeNode.Type
                    |> genNode returnTypeNode)

            let genSignature =
                let spaceBeforeParameters =
                    match b.Parameters with
                    | [] -> sepNone
                    | [ p ] ->
                        let addSpaceBeforeParensInFunDef =
                            match functionName.Content, p with
                            | [ IdentifierOrDot.Ident newIdent ], _ when newIdent.Text = "new" -> false
                            | _, Pattern.Paren _
                            | _, Pattern.Unit _ -> spaceBefore
                            | _, Pattern.Named _
                            | _, Pattern.Wild _
                            | _, Pattern.LongIdent _ -> true
                            | content, _ ->
                                match List.tryLast content with
                                | None -> false
                                | Some(IdentifierOrDot.KnownDot _)
                                | Some IdentifierOrDot.UnknownDot -> true
                                | Some(IdentifierOrDot.Ident ident) -> not (Char.IsUpper ident.Text.[0])

                        ifElse addSpaceBeforeParensInFunDef sepSpace sepNone
                    | _ -> sepSpace

                /// Format everything in one line:
                /// let fn p1 p2 : rt =
                let short =
                    afterLetKeyword
                    +> sepSpace
                    +> genFunctionName
                    +> spaceBeforeParameters
                    +> col sepSpace b.Parameters genPat
                    +> genReturnType false
                    +> sepSpace
                    +> genSingleTextNode b.Equals

                /// Format over multiple lines
                /// AlternativeLongMemberDefinitions or AlignFunctionSignatureToIndentation can influence the equals and return type.
                ///
                /// By default we go with:
                /// let fn
                ///     p1
                ///     p2
                ///     : rt =
                ///
                /// When `rt` is multiline, `=` is placed on the next line:
                /// let fn
                ///     p1
                ///     p2
                ///     : rt
                ///     =
                ///
                /// When the p2 is a multiline tuple, there are different rules formatting rules:
                /// let fn
                ///     p1
                ///     (
                ///         p2_1,
                ///         p2_2,
                ///         p2_3
                ///     ) : rt =
                ///
                /// AlignFunctionSignatureToIndentation will always place `rt` and `=` on their own lines:
                /// let fn
                ///     p1
                ///     p2
                ///     : rt
                ///     =
                ///
                /// This happens regardless whether p2 is a multiline tuple:
                /// let fn
                ///     p1
                ///     (
                ///         p2_1,
                ///         p2_2,
                ///         p2_3
                ///     )
                ///     : rt
                ///     =
                let long (ctx: Context) =
                    let endsWithMultilineTupleParameter ctx =
                        match List.tryLast b.Parameters with
                        | Some(Pattern.Paren parenNode as p) ->
                            match parenNode.Pattern with
                            | Pattern.Tuple _ -> futureNlnCheck (genLongParenPatParameter p) ctx
                            | _ -> false
                        | _ -> false

                    let genParameters = col sepNln b.Parameters genLongParenPatParameter

                    let hasTriviaAfterLeadingKeyword =
                        let beforeInline =
                            match b.Inline with
                            | None -> false
                            | Some n -> n.HasContentBefore

                        let beforeIdentifier = functionName.HasContentBefore

                        let beforeAccessibility =
                            match b.Accessibility with
                            | None -> false
                            | Some n -> n.HasContentBefore

                        beforeInline || beforeIdentifier || beforeAccessibility

                    (onlyIf hasTriviaAfterLeadingKeyword indent
                     +> afterLetKeyword
                     +> sepSpace
                     +> genFunctionName
                     +> indent
                     +> sepNln
                     +> (fun ctx ->
                         let nlnOnSeparateLine =
                             not (endsWithMultilineTupleParameter ctx) || alternativeSyntax

                         (genParameters
                          +> onlyIf nlnOnSeparateLine sepNln
                          +> leadingExpressionIsMultiline
                              (genReturnType nlnOnSeparateLine)
                              (fun isMultiline ->
                                  if (alternativeSyntax && Option.isSome b.ReturnType) || isMultiline then
                                      sepNln +> genSingleTextNode b.Equals
                                  else
                                      sepSpace +> genSingleTextNode b.Equals
                              ))
                             ctx
                     )
                     +> unindent
                     +> onlyIf hasTriviaAfterLeadingKeyword unindent)
                        ctx

                expressionFitsOnRestOfLine short long

            let body = genExpr b.Expr

            let genExpr isMultiline =
                if isMultiline then
                    indentSepNlnUnindentUnlessStroustrup (fun e -> sepSpace +> genExpr e) b.Expr
                else

                let short = sepSpace +> body

                let long =
                    indentSepNlnUnindentUnlessStroustrup (fun e -> sepSpace +> genExpr e) b.Expr

                isShortExpression ctx.Config.MaxFunctionBindingWidth short long

            (genXml b.XmlDoc
             +> genAttrIsFirstChild
             +> genPref
             +> leadingExpressionIsMultiline genSignature genExpr)
        | _ ->
            // Everything value related
            let genAttrIsFirstChild =
                onlyIf (not isRecursiveLetOrUseFunction) (genAttributes b.Attributes)

            let genPref =
                if not isRecursiveLetOrUseFunction then
                    genMultipleTextsNode b.LeadingKeyword +> sepSpace
                else

                (genMultipleTextsNode b.LeadingKeyword
                 +> sepSpace
                 +> genOnelinerAttributes b.Attributes)

            let afterLetKeyword =
                ifElse b.IsMutable (!-"mutable ") sepNone
                +> genInlineOpt b.Inline
                +> genAccessOpt b.Accessibility

            let genValueName =
                match b.FunctionName with
                | Choice1Of2 lid -> genIdentListNode lid
                | Choice2Of2 tuplePat when tuplePat.IsTuple ->
                    expressionFitsOnRestOfLine (genPat tuplePat) (genPat (wrapPatternInParentheses tuplePat))
                | Choice2Of2 pat -> genPat pat
                +> optSingle genTyparDecls b.GenericTypeParameters

            let genEqualsInBinding (ctx: Context) =
                (genSingleTextNode b.Equals +> sepSpaceUnlessWriteBeforeNewlineNotEmpty) ctx

            let genReturnType =
                match b.ReturnType with
                | Some rt ->
                    let hasGenerics = b.GenericTypeParameters.IsSome

                    autoIndentAndNlnIfExpressionExceedsPageWidth (
                        onlyIfCtx (fun ctx -> hasGenerics || ctx.Config.SpaceBeforeColon) sepSpace
                        +> genSingleTextNode rt.Colon
                        +> sepSpace
                        +> genReturnTypeAfterColon rt.Type
                    )
                    +> sepSpaceUnlessWriteBeforeNewlineNotEmpty
                    +> autoIndentAndNlnWhenWriteBeforeNewlineNotEmpty genEqualsInBinding
                | _ -> sepSpace +> genEqualsInBinding

            genXml b.XmlDoc
            +> genAttrIsFirstChild
            +> genPref
            +> (fun ctx ->
                let prefix = afterLetKeyword +> sepSpace +> genValueName +> genReturnType
                let short = prefix +> genExpr b.Expr
                let long = prefix +> indentSepNlnUnindentUnlessStroustrup genExpr b.Expr
                isShortExpression ctx.Config.MaxValueBindingWidth short long ctx
            )

    genNode b (binding +> optSingle (fun inNode -> sepSpace +> genSingleTextNode inNode) b.In) ctx

let genBindings withUseConfig (bs: BindingNode list) : Context -> Context =
    colWithNlnWhenNodeIsMultiline withUseConfig genBinding bs

let genExternBinding (externNode: ExternBindingNode) =
    let genParameters =
        let short =
            col
                sepComma
                externNode.Parameters
                (fun externParameter ->
                    genOnelinerAttributes externParameter.Attributes
                    +> onlyIf externParameter.Attributes.IsSome sepSpace
                    +> optSingle genType externParameter.Type
                    +> onlyIf externParameter.Pattern.IsSome sepSpace
                    +> optSingle genPat externParameter.Pattern
                    |> genNode externParameter
                )

        let long =
            indentSepNlnUnindent (
                // No space after the comma: a comment after the parameter is written after it, before the newline.
                col
                    (sepCommaFixed +> sepNln)
                    externNode.Parameters
                    (fun externParameter ->
                        genOnelinerAttributes externParameter.Attributes
                        +> onlyIf externParameter.Attributes.IsSome sepSpace
                        +> optSingle (fun t -> genType t +> sepSpace) externParameter.Type
                        +> optSingle genPat externParameter.Pattern
                        |> genNode externParameter
                    )
            )
            +> sepNln

        expressionFitsOnRestOfLine short long

    genXml externNode.XmlDoc
    +> genAttributes externNode.Attributes
    +> optSingle (fun staticNode -> genSingleTextNode staticNode +> sepSpace) externNode.Static
    +> genSingleTextNode externNode.Extern
    +> sepSpace
    +> genOnelinerAttributes externNode.AttributesOfType
    +> genType externNode.Type
    +> sepSpace
    +> genAccessOpt externNode.Accessibility
    +> genIdentListNode externNode.Identifier
    +> genSingleTextNode externNode.OpeningParen
    +> genParameters
    +> genSingleTextNode externNode.ClosingParen
    |> genNode externNode

let genOpenList (openList: OpenListNode) =
    col
        sepNlnUnlessLastEventIsNewline
        openList.Opens
        (function
        | Open.ModuleOrNamespace node -> !-"open " +> genIdentListNode node.Name |> genNode node
        | Open.Target node -> !-"open type " +> genType node.Target |> genNode node
        )
    |> genNode openList

let genTypeConstraint (tc: TypeConstraint) =
    match tc with
    | TypeConstraint.Single node ->
        genSingleTextNode node.Typar +> sepColon +> genSingleTextNode node.Kind
        |> genNode node
    | TypeConstraint.DefaultsToType node ->
        genSingleTextNode node.Default
        +> sepSpace
        +> genSingleTextNode node.Typar
        +> sepColon
        +> genType node.Type
        |> genNode node
    | TypeConstraint.SubtypeOfType node -> genSingleTextNode node.Typar +> !-" :> " +> genType node.Type |> genNode node
    | TypeConstraint.SupportsMember node ->
        genType node.Type
        +> sepColon
        +> sepOpenT
        +> genMemberDefn node.MemberSig
        +> sepCloseT
        |> genNode node
    | TypeConstraint.EnumOrDelegate node ->
        genSingleTextNode node.Typar
        +> sepColon
        +> !- $"%s{node.Verb}<"
        +> col sepComma node.Types genType
        +> !-">"
        |> genNode node
    | TypeConstraint.WhereSelfConstrained t -> genType t
    | TypeConstraint.WhereNotSupportsNull node ->
        let short =
            genSingleTextNode node.Typar
            +> onlyIfCtx (fun ctx -> ctx.Config.SpaceBeforeColon) sepSpace
            +> genSingleTextNode node.Colon
            +> sepSpace
            +> genSingleTextNode node.Not
            +> sepSpace
            +> genSingleTextNode node.Null

        let long =
            genSingleTextNode node.Typar
            +> onlyIfCtx (fun ctx -> ctx.Config.SpaceBeforeColon) sepSpace
            +> genSingleTextNode node.Colon
            +> indentSepNlnUnindent (
                genSingleTextNode node.Not
                +> sepNlnWhenWriteBeforeNewlineNotEmptyOr sepSpace
                +> genSingleTextNode node.Null
            )

        expressionFitsOnRestOfLine short long |> genNode node

let genTypeConstraints (tcs: TypeConstraint list) =
    let short = colPre (sepSpace +> !-"when ") wordAnd tcs genTypeConstraint

    let long =
        colPre (sepSpace +> !-"when ") (sepNln +> wordAndFixed +> sepSpace) tcs genTypeConstraint

    autoIndentAndNlnIfExpressionExceedsPageWidth (expressionFitsOnRestOfLine short long)

let genType (t: Type) =
    match t with
    | Type.Funs node ->
        let short =
            col
                sepNone
                node.Parameters
                (fun (t, arrow) ->
                    genType t
                    +> sepSpace
                    +> genSingleTextNode arrow
                    +> sepSpace
                    +> sepNlnWhenWriteBeforeNewlineNotEmpty
                )
            +> genType node.ReturnType

        let long =
            match node.Parameters with
            | [] -> genType node.ReturnType
            | (ht, ha) :: rest ->

            let genTypeAfterArrow (t: Type) (ctx: Context) : Context =
                if hasWriteBeforeNewlineContent ctx then
                    // a
                    //     -> // trivia
                    //         int *
                    //         Long    under `int`: already past the `->` lines, so no extra level
                    //     -> unit
                    indentSepNlnUnindent (genType t) ctx
                elif startsWithTuple t then
                    // a
                    //     -> int *
                    //         Long    one level in: on the `->` column, the next `->` does not parse
                    //     -> unit
                    (sepSpace +> indent +> genType t +> unindent) ctx
                else
                    (sepSpace +> genType t) ctx

            genType ht
            +> indentSepNlnUnindent (
                genSingleTextNode ha
                +> col sepNone rest (fun (t, arrow) -> genTypeAfterArrow t +> sepNln +> genSingleTextNode arrow)
                +> genTypeAfterArrow node.ReturnType
            )

        expressionFitsOnRestOfLine short long |> genNode node
    | Type.Tuple node -> genSynTupleTypeSegments node.Path |> genNode node
    | Type.HashConstraint node -> genSingleTextNode node.Hash +> genType node.Type |> genNode node
    | Type.MeasurePower node -> genType node.BaseMeasure +> !-"^" +> genRational node.Exponent |> genNode node
    | Type.StaticConstant c -> genConstant c
    | Type.StaticConstantExpr node ->
        let addSpace =
            match node.Expr with
            | ParenExpr _ -> sepNone
            | _ -> sepSpace

        genSingleTextNode node.Const +> addSpace +> genExpr node.Expr |> genNode node
    | Type.StaticConstantNamed node ->
        genType node.Identifier
        +> !-"="
        +> addSpaceIfSynTypeStaticConstantHasAtSignBeforeString node.Value
        +> genType node.Value
        |> genNode node
    | Type.Array node ->
        genType node.Type +> !-"[" +> rep (node.Rank - 1) (!-",") +> !-"]"
        |> genNode node
    | Type.Anon node -> genSingleTextNode node
    | Type.Var node -> genSingleTextNode node
    | Type.AppPostfix node -> genType node.First +> sepSpace +> genType node.Last |> genNode node
    | Type.AppPrefix node ->
        // Foo< ^T >           a space inside both brackets: older compilers read `<^` as an
        //                     operator (#803, #984); SDK 8 and 10 no longer do
        // Csv< @"data.csv" >  `<@` opens a quotation (#1209)
        let addExtraSpace =
            match node.Arguments with
            | [] -> sepNone
            | Type.Var node :: _ when String.startsWithOrdinal "^" node.Text -> sepSpace
            | t :: _ -> addSpaceIfSynTypeStaticConstantHasAtSignBeforeString t

        genPrefixApp
            (genType node.Identifier +> optSingle genIdentListNodeWithDot node.PostIdentifier)
            node.LessThen
            node.Arguments
            addExtraSpace
            node.GreaterThan
        |> genNode node
    | Type.StructTuple node ->
        let genOpening: Context -> Context =
            genSingleTextNode node.Keyword +> sepSpace +> sepOpenT

        let short: Context -> Context =
            genOpening
            +> genSynTupleTypeSegments node.Path
            +> genSingleTextNode node.ClosingParen

        let long: Context -> Context =
            // struct (
            //     int *
            //     string
            //     // trivia    after the last element: its newline is the one before the `)`
            // )
            genOpening
            +> indent
            +> sepNln
            +> genSynTupleTypeSegments node.Path
            +> unindentWithTriviaAwareness
            +> sepNlnUnlessLastEventIsNewline
            +> genSingleTextNode node.ClosingParen

        expressionFitsOnRestOfLine short long |> genNode node
    | Type.WithSubTypeConstraint tc -> genTypeConstraint tc
    | Type.WithGlobalConstraints node -> genType node.Type +> genTypeConstraints node.TypeConstraints |> genNode node
    | Type.LongIdent idn -> genIdentListNode idn
    | Type.AnonRecord node ->
        let genStruct =
            match node.Struct with
            | None -> sepNone
            | Some n -> genSingleTextNode n +> sepSpace

        let genOpening =
            match node.Opening with
            | None -> sepOpenAnonRecdFixed +> addSpaceIfSpaceAroundDelimiter
            | Some n -> genSingleTextNode n +> addSpaceIfSpaceAroundDelimiter

        let genAnonRecordFieldType (identifier, t) =
            genSingleTextNode identifier
            +> sepColon
            +> autoIndentAndNlnIfExpressionExceedsPageWidth (genType t)

        let smallExpression =
            genStruct
            +> genOpening
            +> col sepSemi node.Fields genAnonRecordFieldType
            +> addSpaceIfSpaceAroundDelimiter
            +> genSingleTextNode node.Closing

        let longExpression =
            let genAnonRecordFields = col sepNln node.Fields genAnonRecordFieldType

            ifAlignOrStroustrupBrackets
                (genStruct
                 +> sepOpenAnonRecdFixed
                 +> indentSepNlnUnindent (atCurrentColumnIndent genAnonRecordFields)
                 +> sepNln
                 +> genSingleTextNode node.Closing)
                (genStruct
                 +> genOpening
                 +> atCurrentColumn genAnonRecordFields
                 +> addSpaceIfSpaceAroundDelimiter
                 +> genSingleTextNode node.Closing)

        fun (ctx: Context) ->
            let size = getRecordSize ctx node.Fields
            genNode node (isSmallExpression size smallExpression longExpression) ctx

    | Type.Paren node ->
        let genInner (columnAfterParen: int) (ctx: Context) : Context =
            // ( // trivia
            //     Map<string, int>)    a trivia line comment after the `(` ends its line
            let startsOnFreshLine: bool = hasWriteBeforeNewlineContent ctx

            if not startsOnFreshLine && not node.Type.IsFuns then
                genType node.Type ctx
            else

            // The parenthesis opens an offside context at the first token inside it, and a line
            // starting on that column ends it. The lines the type indents clear that column, taken
            // before the trivia after the `(`: a block comment there moves the first token right,
            // and a line left of that token parses. Lines at the type's own indent, a function type's
            // leading tuple or the first after a trivia line comment, come a level before them
            // and clear the `(`:
            // ((string option *
            //     string option)
            //         -> unit)
            let columnToClear: int =
                if startsOnFreshLine || startsWithTuple node.Type then
                    columnAfterParen - 1 + ctx.Config.IndentSize
                else
                    columnAfterParen

            indentPast columnToClear (onlyIf startsOnFreshLine sepNln +> genType node.Type) ctx

        enterNode node.OpeningParen
        +> genSingleTextNodeText node.OpeningParen
        +> (fun ctx -> (leaveNode node.OpeningParen +> genInner ctx.Column) ctx)
        +> genSingleTextNode node.ClosingParen
        |> genNode node
    | Type.SignatureParameter node ->
        genOnelinerAttributes node.Attributes
        +> optSingle (fun id -> genSingleTextNode id +> sepColon) node.Identifier
        +> autoIndentAndNlnIfExpressionExceedsPageWidth (genType node.Type)
        |> genNode node
    | Type.Or node ->
        let short =
            genType node.LeftHandSide
            +> sepSpace
            +> genSingleTextNode node.Or
            +> sepSpace
            +> genType node.RightHandSide

        let long =
            genType node.LeftHandSide
            +> sepSpace
            +> genSingleTextNode node.Or
            +> indentSepNlnUnindent (genType node.RightHandSide)

        expressionFitsOnRestOfLine short long |> genNode node
    | Type.LongIdentApp node ->
        genType node.AppType +> sepDot +> genIdentListNode node.LongIdent
        |> genNode node
    | Type.Intersection node ->
        col
            sepSpace
            node.TypesAndSeparators
            (function
            | Choice1Of2 t -> genType t
            | Choice2Of2 amp -> genSingleTextNode amp
            )
        |> genNode node

let genSynTupleTypeSegments (path: Choice<Type, SingleTextNode> list) =
    let genTs addNewline =
        col
            sepSpace
            path
            (fun t ->
                match t with
                | Choice1Of2 t -> genType t
                | Choice2Of2 node -> genSingleTextNode node +> onlyIf addNewline sepNln
            )

    expressionFitsOnRestOfLine (genTs false) (genTs true)

let addSpaceIfSynTypeStaticConstantHasAtSignBeforeString (t: Type) =
    match t with
    | Type.StaticConstant sc ->
        match sc with
        | Constant.FromText node -> onlyIf (String.startsWithOrdinal "@" node.Text) sepSpace
        | _ -> sepNone
    | _ -> sepNone

let sepNlnBetweenTypeAndMembers (td: TypeDefn) (ctx: Context) : Context =
    match TypeDefn.Members td with
    | [] -> sepNone ctx
    | firstMember :: _ ->

    match TypeDefn.WithKeyword td with
    | Some node when node.HasContentBefore -> enterNode node ctx
    | _ ->

    if ctx.Config.NewlineBetweenTypeDefinitionAndMembers then
        sepNlnUnlessContentBefore (MemberDefn.Node firstMember) ctx
    else
        ctx

[<return: Struct>]
let inline (|ParameterWithTupleTypePattern|_|) (pat: Pattern) =
    match pat with
    | Pattern.Parameter parameterNode ->
        match parameterNode.Type with
        | None -> ValueNone
        | Some t ->

        match t with
        | Type.Tuple _ -> ValueSome()
        | _ -> ValueNone
    | _ -> ValueNone

/// Format a long parentheses parameter pattern in a binding or constructor.
/// Alternate formatting will applied when a paren tuple does not fit on the remainder of the line.
let genLongParenPatParameter (pat: Pattern) =
    match pat with
    | Pattern.Paren patParen ->
        match patParen.Pattern with
        | ParameterWithTupleTypePattern
        | Pattern.Tuple _ ->
            genSingleTextNode patParen.OpeningParen
            +> expressionFitsOnRestOfLine
                (genPat patParen.Pattern)
                (indentSepNlnUnindent (genPat patParen.Pattern) +> sepNln)
            +> genSingleTextNode patParen.ClosingParen
            |> genNode patParen
        | _ -> genPat pat
    | _ -> genPat pat

let genImplicitConstructor (node: ImplicitConstructorNode) =
    let short: Context -> Context =
        enterNode node
        +> genXml node.XmlDoc
        +> onlyIf node.Attributes.IsSome sepSpace
        +> genOnelinerAttributes node.Attributes
        +> onlyIf node.Accessibility.IsSome sepSpace
        +> genAccessOpt node.Accessibility
        +> genPat node.Pattern

    let long: Context -> Context =
        indentSepNlnUnindent (
            (enterNode node
             +> genXml node.XmlDoc
             +> genOnelinerAttributes node.Attributes
             +> onlyIf node.Attributes.IsSome sepNln
             +> expressionFitsOnRestOfLine
                 (genAccessOpt node.Accessibility +> genLongParenPatParameter node.Pattern)
                 (genAccessOpt node.Accessibility
                  +> optSingle (fun _ -> sepNln) node.Accessibility
                  +> genLongParenPatParameter node.Pattern))
            +> (fun ctx -> onlyIf ctx.Config.AlternativeLongMemberDefinitions sepNln ctx)
        )

    // Each layout writes the trivia before the constructor itself, so that it takes the indentation of the long one.
    // Trivia there starts on a line of its own, which makes the short layout multiline and picks the long one:
    //
    //     type Foo
    //         // comment
    //         (x: int) =
    //
    // The trivia after the constructor comes after `as self`, which is part of the node:
    //
    //     type Foo(x: int) as self // comment
    //         =
    expressionFitsOnRestOfLine short long
    +> optSingle
        (fun (selfNode: AsSelfIdentifierNode) ->
            sepSpace
            +> onlyIf selfNode.HasContentBefore indent
            +> (genSingleTextNode selfNode.As +> sepSpace +> genSingleTextNode selfNode.Self
                |> genNode selfNode)
            +> onlyIf selfNode.HasContentBefore unindent
            +> sepSpace
        )
        node.Self
    +> leaveNode node

let hasTriviaAfterLeadingKeyword (identifier: Node) (accessibility: SingleTextNode option) =
    let beforeAccess =
        match accessibility with
        | Some n -> n.HasContentBefore
        | _ -> false

    let beforeIdentifier = identifier.HasContentBefore
    beforeAccess || beforeIdentifier

let genTypeDefn (td: TypeDefn) =
    let typeName: TypeNameNode = TypeDefn.TypeName td
    let withKeyword: SingleTextNode option = TypeDefn.WithKeyword td

    let header =
        let implicitConstructor = typeName.ImplicitConstructor
        let hasAndKeyword = typeName.LeadingKeyword.Text = "and"

        // Workaround for https://github.com/fsprojects/fantomas/issues/628
        let hasTriviaAfterLeadingKeyword =
            hasTriviaAfterLeadingKeyword (Type.Node typeName.Identifier) typeName.Accessibility

        genXml typeName.XmlDoc
        +> onlyIfNot hasAndKeyword (genAttributes typeName.Attributes)
        +> genSingleTextNode typeName.LeadingKeyword
        +> onlyIf hasTriviaAfterLeadingKeyword indent
        +> onlyIf hasAndKeyword (sepSpace +> genOnelinerAttributes typeName.Attributes)
        +> sepSpace
        +> genAccessOpt typeName.Accessibility
        +> genTypeAndParam (genType typeName.Identifier) typeName.TypeParameters
        +> onlyIfNot typeName.Constraints.IsEmpty (sepSpace +> genTypeConstraints typeName.Constraints)
        +> onlyIf hasTriviaAfterLeadingKeyword unindent
        +> leadingExpressionIsMultiline
            (optSingle
                (fun imCtor -> sepSpaceBeforeClassConstructor +> genImplicitConstructor imCtor)
                implicitConstructor)
            (fun isMulti ctx ->
                if isMulti && ctx.Config.AlternativeLongMemberDefinitions then
                    (optSingle genSingleTextNode typeName.EqualsToken) ctx
                else
                    optSingle
                        (fun eq -> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genSingleTextNode eq))
                        typeName.EqualsToken
                        ctx
            )
        |> genNode typeName

    let members: MemberDefn list = TypeDefn.Members td

    match td with
    | TypeDefn.Enum node ->
        let hasMembers = List.isNotEmpty members

        let genEnumCase (node: EnumCaseNode) =
            genXml node.XmlDoc
            +> (
                match node.Bar with
                | None -> sepBar
                | Some bar -> genSingleTextNode bar +> sepSpace
            )
            +> genOnelinerAttributes node.Attributes
            +> genSingleTextNode node.Identifier
            +> sepSpace
            +> genSingleTextNode node.Equals
            +> autoIndentAndNlnWhenWriteBeforeNewlineNotEmpty (sepSpace +> genExpr node.Constant)
            |> genNode node

        header
        +> indentSepNlnUnindent (
            col sepNln node.EnumCases genEnumCase
            +> onlyIf hasMembers sepNln
            +> sepNlnBetweenTypeAndMembers td
            +> genMemberDefnList members
        )
        |> genNode node
    | TypeDefn.Union node ->
        let hasMembers = List.isNotEmpty members

        let unionCases (ctx: Context) =
            match node.UnionCases with
            | [] -> ctx
            | [ singleCase ] when not hasMembers ->
                let hasVerticalBar =
                    ctx.Config.BarBeforeDiscriminatedUnionDeclaration
                    || singleCase.Attributes.IsSome
                    || List.isEmpty singleCase.Fields

                let genCase hasVerticalBar =
                    opt
                        sepSpace
                        node.Accessibility
                        (fun vis -> genSingleTextNode vis +> onlyIfNot singleCase.XmlDoc.IsNone sepNln)
                    +> genUnionCase hasVerticalBar singleCase

                expressionFitsOnRestOfLine
                    (sepSpace +> genCase hasVerticalBar)
                    (indentSepNlnUnindent (genCase true))
                    ctx
            | xs ->
                indentSepNlnUnindent
                    (opt sepNln node.Accessibility genSingleTextNode
                     +> col sepNln xs (genUnionCase true))
                    ctx

        header
        +> unionCases
        +> onlyIf hasMembers (indentSepNlnUnindent (sepNlnBetweenTypeAndMembers td +> genMemberDefnList members))
        |> genNode node
    | TypeDefn.Record node ->
        let hasMembers = List.isNotEmpty members

        let multilineExpression (ctx: Context) =
            let genRecordFields =
                genSingleTextNode node.OpeningBrace
                +> indentSepNlnUnindent (col sepNlnUnlessLastEventIsNewline node.Fields genTypeDefnRecordFieldOrSpread)
                +> sepNlnUnlessLastEventIsNewline
                +> genSingleTextNode node.ClosingBrace

            // These styles leave out the `with`: a comment after it goes after the closing brace.
            let genMembers =
                onlyIf
                    hasMembers
                    (optSingle leaveNode withKeyword
                     +> sepNln
                     +> sepNlnBetweenTypeAndMembers td
                     +> genMemberDefnList members)

            let anyFieldHasXmlDoc =
                node.Fields
                |> List.exists (
                    function
                    | TypeDefnRecordFieldOrSpread.Field fieldNode -> fieldNode.XmlDoc.IsSome
                    | TypeDefnRecordFieldOrSpread.Spread _ -> false
                )

            let aligned =
                opt (indent +> sepNln) node.Accessibility genSingleTextNode
                +> genRecordFields
                +> optSingle (fun _ -> unindent) node.Accessibility
                +> genMembers

            let stroustrup =
                let withKw =
                    match withKeyword with
                    | None -> !-"with"
                    | Some withNode -> genSingleTextNode withNode

                genAccessOpt node.Accessibility
                +> genRecordFields
                +> onlyIf hasMembers (sepSpace +> withKw +> indent +> genMembers +> unindent)

            let cramped =
                sepNlnUnlessLastEventIsNewline
                +> opt (indent +> sepNln) node.Accessibility genSingleTextNode
                +> genSingleTextNodeSuffixDelimiter node.OpeningBrace
                +> atCurrentColumn (
                    sepNlnWhenWriteBeforeNewlineNotEmpty
                    +> col sepNln node.Fields genTypeDefnRecordFieldOrSpread
                )
                +> addSpaceIfSpaceAroundDelimiter
                +> genSingleTextNode node.ClosingBrace
                +> optSingle (fun _ -> unindent) node.Accessibility
                +> genMembers

            match ctx.Config.MultilineBracketStyle with
            | Stroustrup -> stroustrup ctx
            | Aligned -> aligned ctx
            | Cramped when anyFieldHasXmlDoc -> aligned ctx
            | Cramped -> cramped ctx

        let bodyExpr size =
            if hasMembers then
                multilineExpression
            else

            let smallExpression =
                sepSpace
                +> genAccessOpt node.Accessibility
                +> sepSpace
                +> genSingleTextNode node.OpeningBrace
                +> addSpaceIfSpaceAroundDelimiter
                +> col sepSemi node.Fields genTypeDefnRecordFieldOrSpread
                +> addSpaceIfSpaceAroundDelimiter
                +> genSingleTextNode node.ClosingBrace

            isSmallExpression size smallExpression multilineExpression

        let genTypeDefinition (ctx: Context) =
            let size = getRecordSize ctx node.Fields
            let short = bodyExpr size

            if ctx.Config.IsStroustrupStyle && not node.OpeningBrace.HasContentBefore then
                (sepSpace +> short) ctx
            else
                isSmallExpression size short (indentSepNlnUnindent short) ctx

        header +> genTypeDefinition |> genNode node
    | TypeDefn.None _ -> header
    | TypeDefn.Abbrev node ->
        let hasMembers = List.isNotEmpty members

        fun (ctx: Context) ->
            (match node.Type with
             | Type.AnonRecord _ when not hasMembers && ctx.Config.IsStroustrupStyle ->
                 header
                 +> sepSpaceOrIndentAndNlnIfTypeExceedsPageWidthUnlessStroustrup genType node.Type
                 |> genNode node
             | _ ->
                 header
                 +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genType node.Type)
                 +> (
                     match List.tryHead members, withKeyword with
                     | Some firstMember, Some withNode ->
                         indentSepNlnUnindent (
                             genSingleTextNode withNode
                             +> onlyIfCtx
                                 (fun ctx -> ctx.Config.NewlineBetweenTypeDefinitionAndMembers)
                                 (sepNlnUnlessContentBefore (MemberDefn.Node firstMember))
                             +> indentSepNlnUnindent (genMemberDefnList members)
                         )
                     | _ -> sepNone
                 )
                 |> genNode node)
                ctx
    | TypeDefn.Explicit node ->
        let bodyNode = node.Body

        let additionMembers =
            match members with
            | [] -> sepNone
            | h :: _ ->

            sepNlnUnlessContentBefore (MemberDefn.Node h)
            +> indentSepNlnUnindent (genMemberDefnList members)

        match bodyNode.Members, members with
        | [], [] ->
            // Empty class/struct/interface end
            let genBody =
                genSingleTextNode bodyNode.Kind +> sepSpace +> genSingleTextNode bodyNode.End
                |> genNode bodyNode

            header +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth genBody
        | _ ->
            header
            +> indentSepNlnUnindent (
                genSingleTextNode bodyNode.Kind
                +> onlyIfNot bodyNode.Members.IsEmpty (indentSepNlnUnindent (genMemberDefnList bodyNode.Members))
                +> sepNlnUnlessLastEventIsNewline
                +> genSingleTextNode bodyNode.End
                |> genNode bodyNode
            )
            +> additionMembers
        |> genNode node
    | TypeDefn.Augmentation node ->
        header
        +> sepSpace
        +> optSingle genSingleTextNode withKeyword
        +> indentSepNlnUnindent (genMemberDefnList members)
        |> genNode node
    | TypeDefn.Delegate node ->
        header
        +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (
            genSingleTextNode node.DelegateNode
            +> sepSpace
            +> !-"of"
            +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genTypeList node.TypeList)
        )
        |> genNode node
    | TypeDefn.Regular node -> header +> indentSepNlnUnindent (genMemberDefnList members) |> genNode node

let genTypeList (node: TypeFunsNode) =
    let shortExpr =
        col sepSpace node.Parameters (fun (t, arrow) -> genType t +> sepSpace +> genSingleTextNode arrow)
        +> sepSpace
        +> genType node.ReturnType

    let longExpr =
        let rec visit parameters level (continuation: Context -> Context) =
            match parameters with
            | [] -> continuation
            | [ lastType, lastArrow ] ->
                continuation
                +> genType lastType
                +> sepSpace
                +> genSingleTextNode lastArrow
                +> indent
                +> sepNln
                +> genType node.ReturnType
                +> rep (level + 1) unindent
            | (t, arrow) :: tail ->
                let isTuple =
                    match t with
                    | Type.Tuple _ -> true
                    | _ -> false

                visit
                    tail
                    (level + if isTuple then 1 else 0)
                    (continuation
                     +> genType t
                     +> sepSpace
                     +> genSingleTextNode arrow
                     +> onlyIf isTuple indent
                     +> sepNln)

        visit node.Parameters 0 sepNone

    expressionFitsOnRestOfLine shortExpr longExpr |> genNode node

let genTypeInSignature (t: Type) =
    match t with
    | Type.WithGlobalConstraints node ->
        match node.Type with
        | Type.Funs funsNode ->
            let genConstraints =
                let short =
                    ifElse (List.isNotEmpty node.TypeConstraints) (!-"when ") sepSpace
                    +> col wordAnd node.TypeConstraints genTypeConstraint

                let long =
                    ifElse (List.isNotEmpty node.TypeConstraints) (!-"when ") sepSpace
                    +> col (sepNln +> wordAndFixed +> sepSpace) node.TypeConstraints genTypeConstraint

                expressionFitsOnRestOfLine short long

            autoIndentAndNlnIfExpressionExceedsPageWidth (
                leadingExpressionIsMultiline
                    (genTypeList funsNode)
                    (fun isMultiline ->
                        if isMultiline then
                            indentSepNlnUnindent genConstraints
                        else
                            sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth genConstraints
                    )
            )
        | _ -> autoIndentAndNlnIfExpressionExceedsPageWidth (genType t)
    | Type.Funs funsNode -> autoIndentAndNlnIfExpressionExceedsPageWidth (genTypeList funsNode)
    | _ -> autoIndentAndNlnIfExpressionExceedsPageWidth (genType t)

/// Print `...Source` in the record representation of a type definition.
let genTypeSpreadNode (node: TypeSpreadNode) =
    genSingleTextNode node.Dots +> genType node.Type |> genNode node

/// Print one item of the record representation of a type definition.
let genTypeDefnRecordFieldOrSpread (item: TypeDefnRecordFieldOrSpread) : Context -> Context =
    match item with
    | TypeDefnRecordFieldOrSpread.Field node -> genField node
    | TypeDefnRecordFieldOrSpread.Spread node -> genTypeSpreadNode node

let genField (node: FieldNode) =
    let genAccessAndFieldContent =
        genAccessOpt node.Accessibility
        +> (
            match node.Name with
            | None -> genType node.Type
            | Some name ->
                genSingleTextNode name
                +> sepColon
                +> autoIndentAndNlnTypeUnlessStroustrup genType node.Type
        )

    genXml node.XmlDoc
    +> genAttributes node.Attributes
    +> optSingle (fun lk -> genMultipleTextsNode lk +> sepSpace) node.LeadingKeyword
    +> optSingle (fun mk -> genSingleTextNode mk +> onlyIfNot mk.HasContentAfter sepSpace) node.MutableKeyword
    +> ifElseCtx hasWriteBeforeNewlineContent (indentSepNlnUnindent genAccessAndFieldContent) genAccessAndFieldContent
    |> genNode node

let genUnionCase (hasVerticalBar: bool) (node: UnionCaseNode) =
    let shortExpr: Context -> Context = sepSpace +> col sepStar node.Fields genField

    let longExpr: Context -> Context =
        indentSepNlnUnindent (atCurrentColumn (col (sepStar +> sepNln) node.Fields genField))

    let genBar =
        match node.Bar with
        | Some bar -> ifElse hasVerticalBar (genSingleTextNodeWithSpaceSuffix sepSpace bar) (genNode bar sepNone)
        | None -> onlyIf hasVerticalBar sepBar

    genXml node.XmlDoc
    +> genBar
    +> atCurrentColumn (
        // If the bar has a comment after, add a newline and print the identifier on the same column on the next line.
        sepNlnWhenWriteBeforeNewlineNotEmpty
        +> genOnelinerAttributes node.Attributes
        +> genSingleTextNode node.Identifier
        +> optSingle (fun ofNode -> sepSpace +> genSingleTextNode ofNode) node.OfKeyword
    )
    +> onlyIf (List.isNotEmpty node.Fields) (expressionFitsOnRestOfLine shortExpr longExpr)
    |> genNode node

let genTypeAndParam (genTypeName: Context -> Context) (tds: TyparDecls option) =
    match tds with
    | None -> genTypeName
    | Some(TyparDecls.PostfixList _) -> genTypeName +> optSingle genTyparDecls tds
    | Some(TyparDecls.PrefixList _) -> optSingle (fun tds -> genTyparDecls tds +> sepSpace) tds +> genTypeName
    | Some(TyparDecls.SinglePrefix singlePrefixNode) -> genTyparDecl true singlePrefixNode +> sepSpace +> genTypeName

let genInlineOpt (inlineNode: SingleTextNode option) =
    match inlineNode with
    | None -> sepNone
    | Some inlineNode -> genSingleTextNodeWithSpaceSuffix sepSpace inlineNode

let genVal (node: ValNode) (optGetSet: MultipleTextsNode option) =
    let genOptExpr =
        match node.Equals, node.Expr with
        | Some eq, Some e ->
            sepSpace
            +> genSingleTextNode eq
            +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genExpr e)
        | _ -> sepNone

    genXml node.XmlDoc
    +> genAttributes node.Attributes
    +> optSingle (fun lk -> genMultipleTextsNode lk +> sepSpace) node.LeadingKeyword
    +> genInlineOpt node.Inline
    +> onlyIf node.IsMutable (!-"mutable ")
    +> genAccessOpt node.Accessibility
    +> genTypeAndParam (genSingleTextNode node.Identifier) node.TypeParams
    +> ifElse (Option.isSome node.TypeParams) sepColonWithSpacesFixed sepColon
    +> genTypeInSignature node.Type
    +> optSingle (fun gs -> sepSpace +> genMultipleTextsNode gs) optGetSet
    +> genOptExpr
    |> genNode node

let genMemberDefnList mds =
    match mds with
    | [] -> sepNone
    | _ -> colWithNlnWhenMappedNodeIsMultiline false MemberDefn.Node genMemberDefn mds

let genMemberDefn (md: MemberDefn) =
    match md with
    | MemberDefn.ImplicitInherit ic ->
        genSingleTextNode ic.InheritKeyword
        +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genInheritConstructor ic)
        |> genNode (InheritConstructor.Node ic)
    | MemberDefn.Inherit node ->
        genSingleTextNode node.Inherit +> sepSpace +> genType node.BaseType
        |> genNode node
    | MemberDefn.ValField node -> genField node
    | MemberDefn.Member node -> genBinding node
    | MemberDefn.ExternBinding node -> genExternBinding node
    | MemberDefn.DoExpr node -> genExpr (Expr.Single node)
    | MemberDefn.ExplicitCtor node ->
        // Paren/unit patterns respect SpaceBeforeClassConstructor; bare patterns always need a space.
        let sepBeforeCtorPat =
            match node.Pattern with
            | Pattern.Paren _
            | Pattern.Unit _ -> sepSpaceBeforeClassConstructor
            | _ -> sepSpace

        let short =
            genAccessOpt node.Accessibility
            +> genSingleTextNode node.New
            +> sepBeforeCtorPat
            +> genPat node.Pattern
            +> optSingle (fun alias -> sepSpace +> !-"as" +> sepSpace +> genSingleTextNode alias) node.Alias
            +> sepSpace
            +> genSingleTextNode node.Equals
            +> sepSpace
            +> genExpr node.Expr

        let long =
            leadingExpressionIsMultiline
                (genAccessOpt node.Accessibility
                 +> genSingleTextNode node.New
                 +> sepBeforeCtorPat
                 +> autoIndentAndNlnIfExpressionExceedsPageWidth (genLongParenPatParameter node.Pattern)
                 +> optSingle (fun alias -> sepSpace +> !-"as" +> sepSpace +> genSingleTextNode alias) node.Alias)
                (fun isMultiline ctx ->
                    let genExpr = genExpr node.Expr
                    let short = genSingleTextNode node.Equals +> sepSpace +> genExpr

                    let long ctx =
                        if ctx.Config.AlternativeLongMemberDefinitions then
                            indentSepNlnUnindent (genSingleTextNode node.Equals +> sepNln +> genExpr) ctx
                        else
                            (sepSpace +> genSingleTextNode node.Equals +> indentSepNlnUnindent genExpr) ctx

                    if isMultiline then
                        long ctx
                    else
                        expressionFitsOnRestOfLine short long ctx
                )

        genXml node.XmlDoc
        +> genAttributes node.Attributes
        +> expressionFitsOnRestOfLine short long
        |> genNode (MemberDefn.Node md)
    | MemberDefn.LetBinding node -> genBindings true node.Bindings |> genNode (MemberDefn.Node md)
    | MemberDefn.Interface node ->
        genSingleTextNode node.Interface
        +> sepSpace
        +> genType node.Type
        +> optSingle
            (fun withNode ->
                sepSpace
                +> genSingleTextNode withNode
                +> indentSepNlnUnindent (genMemberDefnList node.Members)
            )
            node.With
        |> genNode (MemberDefn.Node md)
    | MemberDefn.AutoProperty node ->
        genXml node.XmlDoc
        +> genAttributes node.Attributes
        +> genMultipleTextsNode node.LeadingKeyword
        +> sepSpace
        +> genAccessOpt node.Accessibility
        +> genSingleTextNode node.Identifier
        +> optPre sepColon sepNone node.Type genType
        +> sepSpace
        +> genSingleTextNode node.Equals
        +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (
            genExpr node.Expr
            +> optSingle (fun gs -> sepSpace +> genMultipleTextsNode gs) node.WithGetSet
        )
        |> genNode (MemberDefn.Node md)
    | MemberDefn.AbstractSlot node ->
        genXml node.XmlDoc
        +> genAttributes node.Attributes
        +> genMultipleTextsNode node.LeadingKeyword
        +> sepSpace
        +> genSingleTextNode node.Identifier
        +> optSingle genTyparDecls node.TypeParams
        +> ifElse node.TypeParams.IsSome sepColonWithSpacesFixed sepColon
        +> genTypeInSignature node.Type
        +> optSingle (fun gs -> sepSpace +> genMultipleTextsNode gs) node.WithGetSet
        |> genNode (MemberDefn.Node md)
    | MemberDefn.PropertyGetSet node ->
        let genProperty (node: PropertyGetSetBindingNode) =
            genInlineOpt node.Inline
            +> genOnelinerAttributes node.Attributes
            +> genAccessOpt node.Accessibility
            +> genSingleTextNode node.LeadingKeyword
            +> sepSpace
            +> col sepSpace node.Parameters genPat
            +> genReturnTypeBinding node.ReturnType
            +> sepSpace
            +> genSingleTextNode node.Equals
            +> sepSpaceOrIndentAndNlnIfExpressionExceedsPageWidth (genExpr node.Expr)
            |> genNode node

        genXml node.XmlDoc
        +> genAttributes node.Attributes
        +> genMultipleTextsNode node.LeadingKeyword
        +> sepSpace
        +> genInlineOpt node.Inline
        +> genAccessOpt node.Accessibility
        +> genIdentListNode node.MemberName
        +> indent
        +> sepNln
        +> genSingleTextNode node.WithKeyword
        +> sepSpace
        +> genProperty node.FirstBinding
        +> optSingle (fun a -> sepNln +> genSingleTextNode a +> sepSpace) node.AndKeyword
        +> optSingle genProperty node.LastBinding
        +> unindent
        |> genNode (MemberDefn.Node md)
    | MemberDefn.SigMember node -> genVal node.Val node.WithGetSet |> genNode node

let genException (node: ExceptionDefnNode) =
    genXml node.XmlDoc
    +> genAttributes node.Attributes
    +> genSingleTextNode node.ExceptionKeyword
    +> sepSpace
    +> genAccessOpt node.Accessibility
    +> genUnionCase false node.UnionCase
    +> optSingle (fun alias -> sepSpace +> sepEqFixed +> sepSpace +> genIdentListNode alias) node.Abbreviation
    +> onlyIf
        (not node.Members.IsEmpty)
        (sepSpace
         +> optSingle genSingleTextNode node.WithKeyword
         +> indentSepNlnUnindent (genMemberDefnList node.Members))
    |> genNode node

let genModuleDecl (md: ModuleDecl) =
    match md with
    | ModuleDecl.OpenList ol -> genOpenList ol
    | ModuleDecl.HashDirectiveList node -> col sepNln node.HashDirectives genParsedHashDirective |> genNode node
    | ModuleDecl.Attributes node -> genAttributes node.Attributes +> genExpr node.Expr |> genNode node
    | ModuleDecl.DeclExpr e -> genExpr e
    | ModuleDecl.Exception node -> genException node
    | ModuleDecl.ExternBinding node -> genExternBinding node
    | ModuleDecl.TopLevelBinding b -> genBinding b
    | ModuleDecl.ModuleAbbrev node ->
        genSingleTextNode node.Module
        +> sepSpace
        +> genSingleTextNode node.Name
        +> sepSpace
        +> sepEqFixed
        +> sepSpace
        +> genIdentListNode node.Alias
        |> genNode (ModuleDecl.Node md)
    | ModuleDecl.NestedModule node ->
        // Workaround for https://github.com/fsprojects/fantomas/issues/2867
        let hasTriviaAfterLeadingKeyword =
            hasTriviaAfterLeadingKeyword node.Identifier node.Accessibility

        genXml node.XmlDoc
        +> genAttributes node.Attributes
        +> genSingleTextNode node.Module
        +> sepSpace
        +> onlyIf hasTriviaAfterLeadingKeyword indent
        +> genAccessOpt node.Accessibility
        +> onlyIf node.IsRecursive (sepSpace +> !-"rec" +> sepSpace)
        +> genIdentListNode node.Identifier
        +> onlyIf hasTriviaAfterLeadingKeyword unindent
        +> sepSpace
        +> genSingleTextNode node.Equals
        +> indentSepNlnUnindent (
            ifElse
                (List.isEmpty node.Declarations)
                (!-"begin end")
                (colWithNlnWhenMappedNodeIsMultiline false ModuleDecl.Node genModuleDecl node.Declarations)
        )

        |> genNode (ModuleDecl.Node md)
    | ModuleDecl.TypeDefn td -> genTypeDefn td
    | ModuleDecl.Val node -> genVal node None

let sepNlnUnlessContentBefore (node: Node) =
    if not node.HasContentBefore then sepNln else sepNone

let colWithNlnWhenMappedNodeIsMultiline<'n>
    (withUseConfig: bool)
    (mapNode: 'n -> Node)
    (f: 'n -> Context -> Context)
    (nodes: 'n list)
    : Context -> Context
    =
    nodes
    |> List.map (fun n -> ColMultilineItem(f n, (mapNode >> sepNlnUnlessContentBefore) n))
    |> (if withUseConfig then
            colWithNlnWhenItemIsMultiline
        else
            colWithNlnWhenItemIsMultilineUsingConfig)

let colWithNlnWhenNodeIsMultiline<'n when 'n :> Node>
    (withUseConfig: bool)
    (f: 'n -> Context -> Context)
    (nodes: 'n list)
    : Context -> Context
    =
    colWithNlnWhenMappedNodeIsMultiline<'n> withUseConfig (fun n -> n :> Node) f nodes

let genModule (m: ModuleOrNamespaceNode) =
    let newline =
        match m.Declarations with
        | [] -> onlyIf m.HasContentAfter sepNln
        | h :: _ -> sepNln +> sepNlnUnlessContentBefore (ModuleDecl.Node h)

    optSingle
        (fun (header: ModuleOrNamespaceHeaderNode) ->
            (genXml header.XmlDoc
             +> genAttributes header.Attributes
             +> genMultipleTextsNode header.LeadingKeyword
             +> indent
             +> sepSpace
             +> genAccessOpt header.Accessibility
             +> onlyIf header.IsRecursive (sepSpace +> !-"rec" +> sepSpace)
             +> optSingle genIdentListNode header.Name
             +> unindent
             |> genNode header)
            +> newline
        )
        m.Header
    +> colWithNlnWhenMappedNodeIsMultiline false ModuleDecl.Node genModuleDecl m.Declarations
    |> genNode m

let addFinalNewline (ctx: Context) =
    let lastTailNode = ctx.WriterEvents.Tail

    let lastEvent =
        if isNull lastTailNode then
            None
        else
            Some lastTailNode.Event

    match lastEvent with
    | Some WriteLineBecauseOfTrivia ->
        if ctx.Config.InsertFinalNewline then
            ctx
        else

        // Due to trivia the last event is a newline, if insert_final_newline is false, we need to remove it.
        ctx.WriterEvents.Remove(lastTailNode)

        { ctx with
            WriterModel =
                { ctx.WriterModel with
                    LineCount = max 0 (ctx.WriterModel.LineCount - 1)
                }
        }
    | _ ->
        if not ctx.Config.InsertFinalNewline then
            ctx
        else
            sepNlnUnlessLastEventIsNewline ctx

let genFile (oak: Oak) =
    (col sepNln oak.ParsedHashDirectives genParsedHashDirective
     +> (if oak.ParsedHashDirectives.IsEmpty then sepNone else sepNln)
     +> col sepNln oak.ModulesOrNamespaces genModule
     |> genNode oak)
    +> addFinalNewline
