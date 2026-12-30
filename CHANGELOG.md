# Changelog

## [9.0.0-alpha-004] - 2026-12-30

### Changed

- Everything that changed in 8.1.4 up to and including 8.1.8, listed under those releases below. [v8.1.4](https://github.com/fsprojects/fantomas/releases/tag/v8.1.4) [v8.1.5](https://github.com/fsprojects/fantomas/releases/tag/v8.1.5) [v8.1.6](https://github.com/fsprojects/fantomas/releases/tag/v8.1.6) [v8.1.7](https://github.com/fsprojects/fantomas/releases/tag/v8.1.7) [v8.1.8](https://github.com/fsprojects/fantomas/releases/tag/v8.1.8)
- The CLI formats and checks a folder with a few large files faster: it starts with the largest file, so that one no longer runs alone at the end. On Linux, the native executable also uses less memory for many files. [#3603](https://github.com/fsprojects/fantomas/pull/3603)

## [9.0.0-alpha-003] - 2026-12-16

### Changed

- The CLI formats and checks many small files faster when they share the same `.editorconfig` settings. [#3590](https://github.com/fsprojects/fantomas/pull/3590)

### Fixed

- Closing bracket after a trailing comment lands at the comment's column. [#3564](https://github.com/fsprojects/fantomas/issues/3564)

## [9.0.0-alpha-002] - 2026-10-21

### Changed

- Everything that changed in 8.1.0, the layout changes and fixes listed under that release below. [v8.1.0](https://github.com/fsprojects/fantomas/releases/tag/v8.1.0)

## [9.0.0-alpha-001] - 2026-10-15

### Changed

- Fantomas checks that its output keeps every `//` and `(* *)` comment of the file. A format run searches its result for each of them, and does not write a result that is missing one, even when it is valid F#. The daemon that editors use refuses such output too, and output that is not valid F#, where it used to send both to the editor. `fantomas doctor` has a `Comments` step that checks, more thoroughly than a format run can afford, that the result keeps every comment and directive of the file under every define combination, a `Parse` step that lists the define combinations the file is parsed under, and ends on a `Verdict`: what a format run would do with the file. `CodeFormatter.FormatDocumentWithValidationsAsync` takes the checks to run as `Validations`, and `FormatResult` has a new field, `Issues`, with what they found, so code that constructs a `FormatResult` has to set it. `DefineParseException.Combinations` holds the defines of each combination that failed, rather than their names. [#1353](https://github.com/fsprojects/fantomas/issues/1353)
- On Linux x64, the `fantomas` tool is an executable compiled with Native AOT. It starts in milliseconds rather than first starting the .NET runtime. The `fantomas` package only names the packages per platform: `fantomas.linux-x64` and, for Alpine, `fantomas.linux-musl-x64` hold the executable, and every other platform installs `fantomas.any`, the tool as it shipped before. [#3171](https://github.com/fsprojects/fantomas/issues/3171)

## [8.1.8] - 2026-12-30

### Fixed

- Type constraints that are one column too long for the line lose the space before `when`, `'T listwhen 'T: comparison`, which is not valid F#. [#3602](https://github.com/fsprojects/fantomas/pull/3602)
- Comment after an `as` pattern that is the only item of a list pattern is removed. [#3602](https://github.com/fsprojects/fantomas/pull/3602)

## [8.1.7] - 2026-12-30

### Changed

- Bump `MessagePack` to `2.5.307`. This clears the NuGet vulnerability warning coming from the transitive dependency of `StreamJsonRpc`. [#3600](https://github.com/fsprojects/fantomas/pull/3600)

### Fixed

- Comment between a member name and its multiline lambda argument is removed. [#3598](https://github.com/fsprojects/fantomas/issues/3598)

## [8.1.6] - 2026-12-29

### Fixed

- With `fsharp_multi_line_lambda_closing_newline = true`, a comment at the end of a lambda in a dotted call, `foo.Bar(fun () -> ...)`, gets one more blank line below it, above the closing `)`, on every format. [#3594](https://github.com/fsprojects/fantomas/issues/3594)

## [8.1.5] - 2026-12-28

### Fixed

- A multiline struct anonymous record with a copy expression, `struct {| source with ... |}`, formats to code that does not compile, as its fields start to the left of the copy expression. [#3431](https://github.com/fsprojects/fantomas/issues/3431)
- A multiline anonymous record with a copy expression, `{| source with ... |}`, formats to code that does not compile when it is between parentheses or `indent_size` is 3, as its fields start on the same column as the copy expression. With an `indent_size` below 4, the fields of some multiline record copies now go in only as far as they need to. [#3593](https://github.com/fsprojects/fantomas/pull/3593)

## [8.1.4] - 2026-12-23

### Fixed

- Operator after a multiline lambda, `try` or loop ends up in its body with a small `indent_size`, or with a longer operator such as `>>=`. The expression before the operator now gets parentheses in that case. An `if` with every branch on one line no longer gets parentheses when the operator is too short to need them. [#2740](https://github.com/fsprojects/fantomas/issues/2740)
- Assigning to a multiline expression between parentheses, `(expr) <- value`, or to an index of one, `(expr).[i] <- value`, adds more parentheses each time it is formatted. [#3591](https://github.com/fsprojects/fantomas/pull/3591)
- Operator after an `if` or `match` whose last branch keeps its indentation (`fsharp_experimental_keep_indent_in_branch`) ends up in that branch. [#3591](https://github.com/fsprojects/fantomas/pull/3591)

## [8.1.3] - 2026-11-19

### Fixed

- `doctor` reports a file whose only change is the newline at its end as a line endings change. It now reports the final newline and the line endings each on its own, against `insert_final_newline` and `end_of_line`, and `--json` carries them as `finalNewline` and `lineEndings` in place of the `line-endings` status. A file that is empty or holds only whitespace gets a warning of its own, since Fantomas leaves it empty whatever `insert_final_newline` asks, and `--json` carries that as `whitespaceOnly` on the `file` key. [#3524](https://github.com/fsprojects/fantomas/issues/3524)

## [8.1.2] - 2026-11-18

### Fixed

- Settings with a word starting with `i` in their editorconfig name, such as `fsharp_keep_indent_in_branch`, are ignored on a system with a Turkish culture. [#3581](https://github.com/fsprojects/fantomas/pull/3581)
- With `fsharp_multi_line_lambda_closing_newline = true`, a comment between a lambda argument and its closing `)` gets one more blank line above the `)` on every format. [#3577](https://github.com/fsprojects/fantomas/issues/3577)

## [8.1.1] - 2026-11-03

### Fixed

- Comment between the type name and the primary constructor is removed. [#3569](https://github.com/fsprojects/fantomas/issues/3569)

## [8.1.0] - 2026-10-21

### Changed

- Multiline tuple type after a cast or type annotation operator goes one level in. [#3561](https://github.com/fsprojects/fantomas/pull/3561)
- Line comment lined up with the first element of its container stays with the elements. [#3561](https://github.com/fsprojects/fantomas/pull/3561)

### Fixed

- Parenthesized function type gets an extra indent level where no outer function type needs it. [#3554](https://github.com/fsprojects/fantomas/issues/3554)
- Multiline tuple in the middle of a function type gives invalid code. [#3556](https://github.com/fsprojects/fantomas/issues/3556)
- Parenthesized function type after an arrow gives invalid code with indent_size 2. [#3557](https://github.com/fsprojects/fantomas/issues/3557)
- Long type test with :? gives invalid code. [#3558](https://github.com/fsprojects/fantomas/issues/3558)
- Line comment after the opening parenthesis of a type moves and breaks the type. [#3559](https://github.com/fsprojects/fantomas/issues/3559)
- Comment between a match pattern and its when guard gives invalid code. [#3560](https://github.com/fsprojects/fantomas/issues/3560)
- Regression: Stroustrup bracket style in anonymous record type parameter is not respected. [#3069](https://github.com/fsprojects/fantomas/issues/3069)
- Space inserted before final > in type parameter. [#2860](https://github.com/fsprojects/fantomas/issues/2860)

## [8.0.10] - 2026-10-14

### Fixed

- Comment after a property accessor is lost. [#3527](https://github.com/fsprojects/fantomas/issues/3527)

## [8.0.9] - 2026-10-14

### Fixed

- Comment before a let in the right-hand side of an infix operator is lost. [#3522](https://github.com/fsprojects/fantomas/issues/3522)

## [8.0.8] - 2026-10-09

### Changed

- Update FCS to 'Add range of the when keyword to SynMatchClauseTrivia', commit 409c7a62ea193ec060e87ccad78636feeb0883f1 [#3531](https://github.com/fsprojects/fantomas/pull/3531)

### Fixed

- Comment after 'when' on its own line is lost. The syntax tree had no range for the `when` keyword of a match clause, so a comment after it had no node on its line to attach to. The parser now records that range, and the comment stays after the keyword. [#3521](https://github.com/fsprojects/fantomas/issues/3521)

## [8.0.7] - 2026-10-05

### Fixed

- Exception abbreviation loses its right-hand side. [#3511](https://github.com/fsprojects/fantomas/issues/3511)
- Static optimization when ^T struct loses struct. [#3514](https://github.com/fsprojects/fantomas/issues/3514)
- Static optimization loses the `and` between its conditions, and reverses its conditions and `when` clauses. [#3516](https://github.com/fsprojects/fantomas/pull/3516)
- static extern inside a type loses static. [#3515](https://github.com/fsprojects/fantomas/issues/3515)

## [8.0.6] - 2026-10-01

### Changed

- Update FCS to 'Record the range of the `of` keyword in SynUnionCaseTrivia', commit 5e9647f158fe282462aba57ed83ada910a91b90e [#3502](https://github.com/fsprojects/fantomas/pull/3502)

### Fixed

- Wrong change of comment's position. The syntax tree had no range for the `of` keyword of a union case or exception, so a block comment after it, as in `exception E of (*name*) string`, was attached to the case name and printed in front of `of`. The parser now records that range, and the comment stays after the keyword. [#1959](https://github.com/fsprojects/fantomas/issues/1959)
- Cursor is lost when placed on `if`, `then` or `else if` keywords. The cursor now keeps its place on `if`, `elif`, `else if`, `then`, `match`, `match!` and `with`. [#3387](https://github.com/fsprojects/fantomas/issues/3387)
- Cursor is lost when placed on the closing bracket of a multiline list or array in the cramped style. [#3506](https://github.com/fsprojects/fantomas/pull/3506)

## [8.0.5] - 2026-09-25

### Changed

- Improved formatting performance. Formatting the source files of dotnet/fsharp allocates around 40% less memory and is roughly 1.4 times faster than `8.0.4`, depending on hardware. The fields of `WriterEvent`, returned by `CodeFormatter.GetWriterEventsAsync`, are renamed so that cases share them: `text` for the strings, `amount` for `IndentBy` and `UnIndentBy`, `column` for the indent and column cases, and `nodeType` and `range` for `NodeEnd`. [#3499](https://github.com/fsprojects/fantomas/pull/3499)
- Update FCS to 'Record the range of the `exception`in SynExceptionDefnRepr', commit 349d6aaf1e4685a72e43b7f4a0708205e4104b4c [#3500](https://github.com/fsprojects/fantomas/pull/3500)

### Fixed

- Comment between doc comment and exception keyword gets shifted. The syntax tree had no range for the `exception` keyword, so a comment between the XML doc or attributes and the keyword was placed in front of the exception name, after the keyword. The parser now records that range, and the comment stays in front of the keyword. [#3483](https://github.com/fsprojects/fantomas/issues/3483)

## [8.0.4] - 2026-09-23

### Fixed

- Infix operator with a computation expression on the right-hand side produces invalid code. `x := { ... }` was read as a computation expression named `(:=) x` and printed as `:= x { ... }`, which does not compile. It is now an infix application and printed as written. [#3494](https://github.com/fsprojects/fantomas/pull/3494)
- Comment after a parameter of an extern binding with attributes is lost. The range of such a binding stopped at its name, so a comment after one of its parameters was not attached to anything. The binding now spans up to its closing parenthesis. [#3494](https://github.com/fsprojects/fantomas/pull/3494)
- Comment after a parameter of a multiline extern binding gets two spaces in front of it. The comma at the end of the line kept its trailing space, and the comment added its own. [#3494](https://github.com/fsprojects/fantomas/pull/3494)
- `in` keyword of `let!` moves to the last `and!` binding. The parser keeps one `in` for a `let!` and its `and!` bindings, and it always went to the last one. It now stays after the binding it followed. [#3494](https://github.com/fsprojects/fantomas/pull/3494)

## [8.0.3] - 2026-09-23

### Fixed

- Second block comment on a line is lost and the next expression moves onto the comment line. A line that holds several comments and no code, such as `(* b *) (* c *)`, was read as one block comment next to code per comment, and there was no code on that line to attach them to. The first one ended up in front of the next expression, pulling it onto the comment line, and the others were dropped. Such a line is now one comment on a line of its own, printed as it was written. [#3487](https://github.com/fsprojects/fantomas/issues/3487)
- Idempotency problem when a comment follows a multiline infix expression in a let binding. A comment on its own line after `c +` and `d`, at the column of both, was attached to `d` rather than to `c + d`. That made the expression multiline, so the operator moved to the start of the next line, and on the next format the comment went to the whole expression and it was joined onto one line again. An indented comment now goes after the outermost preceding node that starts a line at its column, and only falls back to a node further along a line when there is none. [#3488](https://github.com/fsprojects/fantomas/issues/3488)

## [8.0.2] - 2026-09-22

### Fixed

- Code comment inside match-expression leads to additional blank line. A comment that ends the multi-line body of a `match` clause, and then any blank lines the author kept after it, came out with one blank line more than the source had. The same happened before `else`, `finally`, `end` and the next field of a record, whenever the indented body before them ended in a comment. Since `8.0.0` the unindent that closes such a body leaves the comment's newline at the very end of what was written, and the separator the enclosing construct writes next then opened a second line. Those separators now skip their newline when the comment already wrote one, as the closing brace of a record has done since `8.0.0`. Blank lines the author kept, and the ones Fantomas puts between multi-line members and bindings, are unchanged. [#3484](https://github.com/fsprojects/fantomas/issues/3484)

## [8.0.1] - 2026-09-21

### Fixed

- Remove TailCall shim from Fantomas.FCS. [#3476](https://github.com/fsprojects/fantomas/pull/3476)
- Fantomas 8 with use bindings in fsx-file. A `use` at the top level of a script makes the parser warn that it is treated as `let`, and the check Fantomas runs over its own output refused the file on that warning. The warning is about the source as the author wrote it, not about anything the formatter changed, so it is now one of the warnings the check tolerates. [#3478](https://github.com/fsprojects/fantomas/issues/3478)
- Unexpected de-indent after trivia after expression. A comment at the end of a `match` that closes a computation expression, or a `let` body, pushed the closing brace and the next binding one level too far to the right. The unindent before the closing line was placed in front of the comment's newline, where the `match` still held the column it had claimed and restored its own indent on the way out, undoing the unindent. The newline now moves past those restores, so the line after the comment starts at the outer level. [#3481](https://github.com/fsprojects/fantomas/issues/3481)

## [8.0.0] - 2026-09-15

### Changed

- Stable release.

## [8.0.0-beta-003] - 2026-09-12

### Changed

- Updated the packages the command line tool is built against: `editorconfig` to `0.18.0`, `Serilog` to `4.4.0`, `Spectre.Console` to `0.57.2` and `System.IO.Abstractions` to `22.2.0`. Only one of these is visible in what Fantomas does: `editorconfig` `0.18.0` scopes its cache of the `.editorconfig` files it has read to the parser that reads them, where it used to share one statically. Fantomas keeps a single parser for the process, so a file is still read once and no more. `Fantomas.Core` asks for the same `FSharp.Core` it always did, so nothing referencing it has to move. [#3468](https://github.com/fsprojects/fantomas/pull/3468)

## [8.0.0-beta-002] - 2026-09-08

### Fixed

- Unexpected symbol '<' in expression - Fantomas 8 regression. When the left-hand side of `=`, `>`, `<`, `%` or `%%` spans several lines, the operator takes a line of its own one level in, as `8.0.0-beta-001` introduced. That level was measured from the enclosing indent rather than from the column the left-hand side starts at. The two are the same at the start of a binding, and differ after something like `&& (`, where the operator then landed on the column of the left-hand side and was offside: the parser read `<` as the start of a type application and rejected the output. The layout now asks where its fresh line would land and adds whole indent levels until that clears the left-hand side, the way a chain's dots have cleared its head since `8.0.0-alpha-024`, so the operator and the right-hand side sit one level to the right of it and every column stays a multiple of the indent size. That shared step is `indentPast` in `Context.fs`, the helper [#3446](https://github.com/fsprojects/fantomas/issues/3446) asked for once a second caller turned up. [#3463](https://github.com/fsprojects/fantomas/issues/3463)

## [8.0.0-beta-001] - 2026-09-01

### Changed

- `=`, `>`, `<`, `%` and `%%` cannot start a line at the column of their left-hand side: there the parser reads `=`, `>` and `<` as the `=` of a binding, and reads `%` and `%%` inside a quotation as a splice. Fantomas already kept them off that column, but did so with the layout that keeps the right-hand side beside the operator whenever it is short enough to fit, which needs the page width and a column count to predict and moves a `0` around when an unrelated part of the line changes length. It now follows the rule proposed in [fsharp/fslang-design#836](https://github.com/fsharp/fslang-design/issues/836): the expression fits on one line, or it does not and the operator stays with the left-hand side while the right-hand side moves one level in, or the left-hand side itself spans several lines, in which case the operator and the right-hand side each take a line of their own. `fsharp_multiline_bracket_style = stroustrup` still overrides this for a right-hand side that opens a bracket, which keeps hugging the operator. This is the first beta of `8.0.0`: the style guide for this is not settled yet, so give it a try and report back on [the design issue](https://github.com/fsharp/fslang-design/issues/836) if something reads worse than what it replaces. [#3434](https://github.com/fsprojects/fantomas/pull/3434)

## [8.0.0-alpha-026] - 2026-08-29

### Changed

- `fsharp_multiline_bracket_style = stroustrup` now applies to object expressions, so `{` stays on the line that opens the binding and `new T with` moves below it. Up to now object expressions were printed by the `aligned` branch whatever the setting said, which left `{ new T with` on one line and made stroustrup the only bracket style that did not reach every bracket it names. The [Microsoft style guide](https://learn.microsoft.com/en-us/dotnet/fsharp/style-guide/formatting#formatting-object-expressions) writes the form out under "Formatting object expressions" and Fantomas now produces it character for character. This was left alone in the belief that the layout was an offside error waiting to happen; it is not, and the compiler accepts it in a binding, a list item, a function argument, a lambda body, a match clause and a nested `let` alike. An object expression under stroustrup now lands where a record already landed in each of those positions. `aligned`, which is the default since `8.0.0-alpha-002`, and `cramped` are untouched. [#2990](https://github.com/fsprojects/fantomas/issues/2990)
- `fsharp_multiline_bracket_style = stroustrup` now survives a binding whose signature broke across lines, and a match clause under `fsharp_experimental_keep_indent_in_branch`. Both were printed by branches written before stroustrup existed and never given a stroustrup-aware counterpart, so the setting was quietly overruled in each: a `let` whose parameters wrapped left its `=` alone on a line and indented the bracket below it, and a match clause under keep-indent did the same below the arrow. They now read `= {` and `| _ -> {`, with the items one level in and the closing bracket back at the column the binding or the clause started from, which is what the same code already produced when the signature fitted on one line or the setting was off. This reaches every bracket the setting names, so records, update records, anonymous records, anonymous structs, lists and arrays move with the object expressions of the entry above rather than behind them. The closing bracket of a match clause stays two columns right of the bar, because on the bar's own column the `|` of the next clause no longer parses. [#3450](https://github.com/fsprojects/fantomas/pull/3450)

## [8.0.0-alpha-025] - 2026-08-28

### Fixed

- A `!` line of a `.fantomasignore` takes a path back out again even when a line above it matched the folder holding that path, so `sub/*` followed by `!sub/keep` formats and checks the files under `sub/keep`. Since `8.0.0-alpha-016` a folder an ignore file names is never opened, which is what a folder pattern should mean and is not what it can mean here: closing `sub` decides that `sub/keep` is not there, and the line that would have taken it back out is never reached. The files were not reported as ignored, they were never found, so `--check` passed over a scope smaller than the ignore file describes and `doctor`, which asks about one file and answers correctly, disagreed with the run about that same file. An ignore file that negates anything now leaves every folder open and asks about the files inside one at a time, which is what every version up to `8.0.0-alpha-015` did. An ignore file with no `!` line in it still closes the folders it names. [#3447](https://github.com/fsprojects/fantomas/issues/3447)

## [8.0.0-alpha-024] - 2026-08-28

### Fixed

- The dots of a chain that breaks are indented past the head of the chain, instead of landing on the head's own column or to the left of it. A dot on the head's column reads as a new item rather than as the chain continuing, and inside a parenthesis the parser refuses the output outright: `let v = ((someObject.First(a).Second(b).Third(c)))` at two-space indentation produced code Fantomas would not accept from itself, so the file was left unformatted with a bug report on the console. The dots now step one indent level at a time until they clear the head, which keeps every column a multiple of the indent size; a chain whose dots already cleared its head is untouched. This replaces a branch that anchored a parenthesised chain on its opening parenthesis, written when only a real dot chain reached it. Since `8.0.0-alpha-014` a dotted long identifier is a chain too, so it also fired for the likes of `Seq.map`, which never breaks, and moved a lambda written behind such a call three columns for no reason. [#3445](https://github.com/fsprojects/fantomas/pull/3445)

## [8.0.0-alpha-023] - 2026-08-28

### Fixed

- An operator that starts with a star keeps a space on either side of it inside the parentheses wherever its name is written, so `val inline ( *. ): ...` and `abstract member ( *. ): ...` survive formatting. Only `let ( *. ) a b = ...` was spaced before; a `val` in a signature file and an abstract member in either kind of file came out as `(*.)`, which opens a block comment and swallows the rest of the file. Multiplication is unaffected, because `(*)` is a token the lexer knows. [#3443](https://github.com/fsprojects/fantomas/pull/3443)

## [8.0.0-alpha-022] - 2026-08-27

### Added

- Extension members on tuple types, `type (int * int) with ...` and `type struct (int * int) with ...`, format instead of failing. The parser accepts them since [dotnet/fsharp#19602](https://github.com/dotnet/fsharp/pull/19602), and a type definition's name is now any type in the Oak tree rather than only an identifier. The tuple prints as written; no layout decision was added for it. [#3436](https://github.com/fsprojects/fantomas/pull/3436)

### Changed

- Update FCS to 'Rotate [<return: X>] attributes during binding normalization', commit 74ec4f7df70717a162d6ffd23007603cf298fb8b [#3436](https://github.com/fsprojects/fantomas/pull/3436)

## [8.0.0-alpha-021] - 2026-08-27

### Fixed

- A call in the middle of a chain keeps its parenthesis against the member name when its lambda argument no longer fits, and breaks behind it instead. Up to now the whole argument moved down a line, `(` and all, which is what the last call of a chain does, but for an earlier one it changes what the code means: `a.Foo (x).Bar()` passes `(x).Bar()` to `Foo` rather than calling `Bar` on the result. With a call behind it the compiler rejected the result with "This argument expression needs parentheses"; with a plain member behind it, such as `.Value`, nothing warned at all and the member quietly became part of the argument. Hanging the parameters under `(fun` would keep the parenthesis in place too, and the F# style guide rules that out, because the column they hang from is the length of the member name. The closing `)` answers to `fsharp_multi_line_lambda_closing_newline` as it did before, and the last call of a chain is untouched, since nothing follows it to be swallowed. [#3432](https://github.com/fsprojects/fantomas/issues/3432)

## [8.0.0-alpha-020] - 2026-08-27

### Fixed

- A list or an array on the right of `=`, `>`, `<`, `%` or `%%` is indented from the binding again, so `let a = b = [ ... ]` breaks to `b = [` with its items one level in and the `]` back at the column of `b`. Since `8.0.0-alpha-003` both the items and the closing bracket sat a further level to the right. The right-hand side of these operators is indented so that a comment between the operator and that side lands below the operator, which is what [#2944](https://github.com/fsprojects/fantomas/issues/2944) asked for, and so that the lines under a chain or an application are not read as a continuation of the left-hand side. A list or an array needs neither: its bracket says where the right-hand side begins and indents its items from the left-hand side by itself, so indenting it again pushed the items and the closing bracket a level too far. This concerns `aligned`, which is the default, and `stroustrup`. `cramped` lines the items up under the opening bracket, so the indent never reached them and nothing changes there. Right-hand sides that open a bracket in some other way, such as `seq { }`, `<@ @>`, `begin ... end` and `new T(...)`, still carry the extra level; where a no-break operator should put what follows it is a wider question than this fix. [#3428](https://github.com/fsprojects/fantomas/issues/3428)

## [8.0.0-alpha-019] - 2026-08-26

### Fixed

- A call on a constant receiver keeps its parenthesis tight, so `"yow".Substring (0, 3)` and `3L.ToString ()` come out as `"yow".Substring(0, 3)` and `3L.ToString()`. `8.0.0-alpha-018` gave a constant receiver a space it was never meant to have. The rule there says a call keeps the space only when the whole thing being called is a plain dotted name, and the comment agreed at [fslang-design#648](https://github.com/fsharp/fslang-design/issues/648) lists `"yow".Substring(0, 3)` under "a receiver that is not a name", beside `(f x)` and `[ 1; 2 ]`. The alpha carved constants back out on the reasoning that a constant is atomic rather than bracketed, which went past what was agreed and was not deliberate. A constant is a value, the rule asks for a name, so it goes tight. A type parameter really is a name, so `'T.set_StaticProperty (3)` is unaffected. [#3426](https://github.com/fsprojects/fantomas/pull/3426)

## [8.0.0-alpha-018] - 2026-08-26

### Added

- `doctor` names the `.fantomasignore` above the one that governs a file, when a pattern in it would have skipped that file. Fantomas reads the nearest ignore file at or above a file and no other, so a pattern written at the root of a repository has no effect on a folder that has an ignore file of its own beside it. Up to now the report named the ignore file that did decide and said nothing about the one that did not, which answers "which file" and leaves "then why did mine not" for the reader to work out. It quotes the pattern that would have matched, with its line number, the way it already quotes the line that decided. `--json` carries every ignore file above the governing one under `shadowed`, each with `wouldIgnore` and the lines of it that match, whether or not it would have decided anything. [#3423](https://github.com/fsprojects/fantomas/pull/3423)

### Changed

- The settings that ask for a space before the parenthesis of a call, `fsharp_space_before_uppercase_invocation` and `fsharp_space_before_lowercase_invocation`, now get a say only when the whole thing being called is a plain dotted name. Put a call, an index, a bracketed receiver, or a type application anywhere in it, and the parenthesis stays tight whatever the settings ask for. On default settings `xs.map(fun a -> a + 1).filter (fun a -> a > 1)` becomes `xs.map(fun a -> a + 1).filter(fun a -> a > 1)`, which is the report this started from, and `Foo().bar ()` and `myList.[7].someFunction (arg)` lose their space for the same reason. A plain dotted name is untouched however long it gets, so `List.map (f)` and `Fantomas.FCS.Text.Range.unionRanges (r1, r2)` keep the space they had, and so is a literal or type parameter receiver, since `"yow".Substring (0, 3)` and `'T.set_StaticProperty (3)` are atomic rather than bracketed. Agreed at [fslang-design#648](https://github.com/fsharp/fslang-design/issues/648) and written up under [Formatting chain expressions](https://fsprojects.github.io/fantomas/docs/end-users/Chains.html). [#3425](https://github.com/fsprojects/fantomas/pull/3425)
- A type application now makes a call tight with no chain in sight, which is the part of the change above most likely to catch you out, because it reaches ordinary generic calls rather than fluent code. On default settings `unbox<bool> (value)`, `f<int> (x)`, `List.map<int> (f)` and `jsOptions<Vis.Options> (fun o -> ...)` all lose their space, since `fsharp_space_before_lowercase_invocation` is `true` and each of those is a lower-case name carrying type arguments. An upper-case generic call such as `Dictionary<string, int>(x)` was already tight by default and only moves if `fsharp_space_before_uppercase_invocation` is on. Fantomas does not add parentheses, so the far more common form without them, `unbox<int> obj`, is left exactly as written and never comes into it. [#3425](https://github.com/fsprojects/fantomas/pull/3425)

### Fixed

- More expression forms count as open-ended, so a record, list, array or tuple that holds one of them in a non-last position stays multiline instead of collapsing onto a line that means something else. [#3279](https://github.com/fsprojects/fantomas/issues/3279) settled `fun`, `if`, `match` and `try`, and left the forms that wrap one of those or end in one: `lazy`, `yield`, `return`, `do`, `assert` and `fixed`, an assignment such as `x.P <- fun y -> y`, and `let x = 1 in body`. `{ A = 1; B = lazy fun x -> x; C = 3 }` reads back as a lambda that swallowed `C = 3`. A wrapper around something that closes on its own, `lazy a` or `x.P <- 1`, collapses as it always did. When this happens, why, and how to get the single line back is written up under [Open-ended expressions](https://fsprojects.github.io/fantomas/docs/end-users/OpenEndedExpressions.html). [#3424](https://github.com/fsprojects/fantomas/pull/3424)

## [8.0.0-alpha-017] - 2026-08-25

### Added

- `fantomas doctor <file>` walks one file through everything Fantomas does to it and reports what happened at each step: whether the path is a file Fantomas formats, which `.fantomasignore` governs it and which line of that file decided, which settings apply and which `.editorconfig` set each one, what formatting produced and where the result first parts from the file, whether Fantomas accepts its own output, and whether formatting that output again leaves it alone. It writes nothing, so it is safe against a working tree you have not committed. Every question it answers was answerable before only by reading two configuration formats by hand and knowing the order Fantomas resolves them in. It takes one file rather than a folder, because the answers differ per file, and it exits 0 for a file it could diagnose whatever it found, 1 for a path it cannot look at or a step that failed. `--json` writes the same walk as one document with a key per step. [#3421](https://github.com/fsprojects/fantomas/pull/3421)
- The `.fantomasignore` line that matched a path is now knowable rather than only the yes or no. `doctor` quotes it with its line number, the way `git check-ignore -v` does, and names every line that matches when more than one does, since a `!` pattern further down is exactly the case nobody spots by eye. [#3421](https://github.com/fsprojects/fantomas/pull/3421)
- `doctor` decides whether a file would be rewritten the way a format run decides it, by comparing the text as it is. A file whose line endings are the only thing out of step is therefore reported as needing formatting, where `fantomas check` deliberately overlooks that difference and calls the same file already formatted. What it reports is where the file and the result first part, rather than a count of the lines that differ by position: that is not a count of edits, because splitting one long line into five moves every line below it. [#3421](https://github.com/fsprojects/fantomas/pull/3421)
- A file under a folder a compiler or a package manager wrote, such as `obj`, is named as such by `doctor`. A run over the tree above it never opens that folder, whatever the ignore file says, and sending its owner to read their `.fantomasignore` sends them to read the wrong file. [#3421](https://github.com/fsprojects/fantomas/pull/3421)

### Changed

- Breaking: output that Fantomas will not accept from itself is reported as what it is, and shows you the part of that output it would not accept. `Fantomas produced code that is not valid F#.` read as though the file were at fault, and reaching it always means the opposite: the input parsed, or a parse failure would have been reported instead. The report now says that nothing was written and the file is untouched, that this is a bug in Fantomas rather than a problem with the code, and where to report it, in the shape a parse failure and an unmodellable construct already print. [#3419](https://github.com/fsprojects/fantomas/pull/3419)
- Breaking: that report carries what the parser said about the rejected output, and the lines of the output around it with a caret under the failure, so there is a small reproduction to cut from it. Up to now the run said only that something was invalid, and finding out what meant running again with `--force` and reading the result. The diagnostics carry no line and column of their own: the output they would count into is written nowhere, so a position in it is a coordinate you cannot follow, and a path an editor could open would take you to the wrong line of the right file. The carets say where, and the report says out loud that the lines below it are the output rather than your file. `--json` carries the same diagnostics in the `diagnostics` array a parse failure already uses. `fantomas check` reports all of it the same way, where it used to run the whole explanation on after `could not be checked:`. [#3419](https://github.com/fsprojects/fantomas/pull/3419)
- The two reports that ask you to file a bug, for output Fantomas would not accept and for a construct it cannot model, name one place to send it rather than two. They used to add the issue tracker as an alternative for a file too large for the online tool to carry, which offered a choice at the point somebody least wants one. [#3419](https://github.com/fsprojects/fantomas/pull/3419)
- Breaking: `Fantomas.Core.CodeFormatter.IsValidFSharpCodeAsync` became `ValidateFSharpCodeAsync` and answers with a `ValidationResult` rather than a `bool`. Read `.IsValid` off it where the verdict was all you wanted; `.Diagnostics` is what Fantomas refused, positioned, and is empty exactly when the source is valid. The boolean discarded it, so anything that had to say why had to parse the source a second time to find out, which is why the tool could not show you its own bad output. A warning Fantomas tolerates, such as [#3396](https://github.com/fsprojects/fantomas/issues/3396) on IWSAM types, is not among them. [#3419](https://github.com/fsprojects/fantomas/pull/3419)

### Fixed

- A `[<return: ...>]` attribute written in front of an `extern` declaration was dropped from the output. The parser moves such an attribute out of the binding's attribute list and into its arity information, and the `extern` path never looked there, so the line was silently deleted. Bindings already put those attributes back; `extern` now does the same. An attribute written on the return type itself, `extern [<MarshalAs(UnmanagedType.I1)>] bool f(int options)`, is reported in both places and stays where it was written. [#3420](https://github.com/fsprojects/fantomas/issues/3420)

## [8.0.0-alpha-016] - 2026-08-25

### Added

- `fantomas check <paths>` and `fantomas daemon`, beside the `--check` and `--daemon` flags that named them. Both flags keep working and are not deprecated, so no pipeline and no editor integration has anything to change; each means exactly what its command means. The commands exist because a command can have a `--help` page of its own and a flag cannot: `fantomas check --help` lists the flags checking has any use for and leaves out the ones it would refuse. When standard error is a terminal, the older spelling prints a one line note saying how it is spelled now; a redirected stream never sees it, so it stays out of build logs and out of the daemon an editor starts. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- `fantomas profile <paths>`, replacing the `--profile` flag. It formats one file at a time so the timings can be compared, writes nothing, reports every file slowest first with its line count and the number of define combinations it had to format, and ends with a total. `--profile` measured files formatted in parallel, so each stopwatch recorded wall clock under contention: a six line signature file and a file of several thousand lines came back with the same figure. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- A `--help` page for each command. `fantomas --help` is the overview, with the commands, the flags, worked examples and links; `fantomas check --help`, `fantomas profile --help` and `fantomas daemon --help` are about one command each. Which flags a command's page lists is asked of the same rule that refuses them at run time, so the page cannot come to disagree with the tool. Every page names the tool the way this run was started, so a local tool install is shown `dotnet fantomas` rather than a command it does not have. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- `--flag=value` alongside `--flag value`, so `--out=build` and `--verbosity=d` work. Only the space separated form was accepted before, and `--out=build` was read as an input path that does not exist. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- `--` ends the flags, so a path beginning with a dash can be named after it. It used to be read as an input path itself, which meant no such path could be given at all. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- `--json` for `fantomas profile`, carrying the same files as the text report with each file's line count, define combinations and milliseconds, and the run's own total as `elapsedMilliseconds`. Ordered by path rather than slowest first, since a reader that wants them by time can sort them. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Running with no path at all formats the folder you are in, so `fantomas` is `fantomas .`, and `check` and `profile` read a bare invocation the same way. Formatting and checking used to refuse with `No input path provided.` This is what `ruff format` and `dotnet format` do. Note that it walks every F# file below the working directory, and that a `.fantomasignore` in a repository below it governs only that repository's files. [#3416](https://github.com/fsprojects/fantomas/pull/3416)

### Changed

- Breaking: `Fantomas.Core.ParseException` now derives from `FormatException`, as the other exceptions the library raises already did, so `:? FormatException` catches every way formatting can fail. It could not before: it was declared with F#'s `exception` keyword, which cannot name a base class. Its `Message` names the first error by position instead of dumping every diagnostic record through `%A`, and the records are reachable as `.Diagnostics` rather than only by matching the exception pattern. Code matching `| ParseException diagnostics ->` becomes `| :? ParseException as e -> e.Diagnostics`; raising and constructing it are unchanged. [#3415](https://github.com/fsprojects/fantomas/pull/3415)
- A construct Fantomas cannot model is now reported through the same mechanism as a parse failure, instead of as a `%A` dump of a syntax tree node in the middle of the message. The report says in words what could not be modelled, names the union case responsible, positions it in the file being formatted rather than in the `tmp.fsx` the parser was handed, and draws a snippet of the source with a caret under the construct, so the enclosing declaration is visible without having to bisect the file by hand. The syntax tree node is still reported, at `--verbosity d`, where it serves whoever triages the issue rather than whoever files it. This covers every such report, from a type the transformer has no Oak node for to the chain and leading-keyword invariants behind it. `--check` and the daemon position them the same way, so an editor shows its user the snippet rather than a bare line and column. [#3415](https://github.com/fsprojects/fantomas/pull/3415)
- Breaking: everything a format or check run prints was rewritten. Each file gets a sentence of its own opening with a status character, `+ src/A.fs was formatted.`, and the run ends with a line of counts, `2 files formatted, 30 unchanged.` This replaces the bordered table of headings that a folder run printed, which bypassed the logger and so carried no timestamp at `--verbosity d` while everything around it did. A run over a single named file is answered on its own terms and has no summary added to it. Any script reading this output needs updating; `--json` exists for a caller that has to act on the result rather than read it. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: the `.fantomasignore` that applies to a file is found by walking up from that file, rather than from the directory Fantomas was started in. This is what the daemon has always done, and of everything in this release it is the change most likely to be noticed. Where you run the command from no longer decides which ignore file applies: `cd tools && fantomas ../src` used to match files under `src` against `tools/.fantomasignore`, and could skip every one of them on the strength of an ignore file that had nothing to do with them, while never reading the one sitting above `src`. In the other direction, an ignore file in a subfolder was honoured by an editor and invisible to a pipeline, so the same file was skipped in one and formatted in the other; a nested ignore file that used to have no effect on a command line run now has one. Fantomas still reads one ignore file per file, the nearest at or above it, and does not merge in the ones above that. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: a folder that `.fantomasignore` names is no longer opened. Up to now every file inside it was found and then rejected one at a time; the folder is now passed over, so nothing inside it is read, counted or reported. A folder pattern spelled with a trailing separator, `vendor/`, closes the folder as `vendor` always did. Nothing is formatted that was not formatted before. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: a run that skipped files no longer says how many. The count could not be honest: an ignore pattern naming a file can be counted, and one naming a folder cannot, because the folder is never opened and what is inside it is unknown by design. A number right about the first and blind to the second reads as though it covered both. A file named on the command line still gets a line of its own, since a count is the only other place a path could be accounted for and no count carries this one; a file found by walking a folder, and the folder itself, are named at `--verbosity d`. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: `--json` no longer names a file that `.fantomasignore` matched, and `ignored` is no longer a status a file can carry. Nothing counts them in its place, for the reason above: `files` is what the run looked at. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: a token beginning with a dash that is not a flag Fantomas has is reported as an unknown flag, with the nearest flag it could be a misspelling of. `fantomas --chek src` said `Input path '--chek' not found.` and now says `'--chek' is not a Fantomas flag. Did you mean '--check'?` Every unrecognised token used to be taken for an input path, so a misspelled flag was reported as a file that is not there. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: a malformed command line exits 1 rather than 2. The documented exit codes have only ever been 0, 99 and 1; 2 came from the argument parser and was never one Fantomas chose. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: repeating a flag is allowed and the last one wins, where it used to be refused outright with `argument '--check' has been specified more than once`. This is the Unix norm and stops a script that builds its arguments up from failing on a duplicate. `--out` is the exception and is still refused, because it decides where files are written and choosing between two of them quietly is choosing where the work lands. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: a file that could not be parsed is reported as `src/A.fs could not be parsed by Fantomas:` rather than `Fantomas could not parse src/A.fs:`, and a construct that could not be modelled as `src/A.fs could not be formatted by Fantomas:`. Every line of a report now begins with the path it is about, so the column can be read down. A script matching on the old text needs updating. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: `--check` no longer reports a file that will not parse twice, once as an error and once as needing formatting. It is an error and nothing else, which is also what its exit code has always said. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: `--force` announces invalid output as a warning on standard error rather than on standard out, and says what happened: `src/A.fs was formatted, but the result is not valid F# code. It was written because --force was given.` It says Fantomas wrote F# it believes is not valid, which is the opposite of the ordinary run of things standard out carries. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- `--version` prints the commit hash trimmed to the short form the `--help` page has always shown, and the whole of it at `--verbosity d`. `Fantomas.Client` is unaffected: it cuts the version at `+` and drops the build metadata whatever it holds. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- A failure says what went wrong at any verbosity. The exception's message used to be kept for `--verbosity d` and nothing printed in its place at normal, so an unreadable file reported only `A.fs could not be formatted.` and left `Access to the path is denied` behind a flag nobody knew to pass. Detailed verbosity now adds the type and the stack trace below that line rather than instead of it. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Colour is used where the terminal takes it and dropped where it does not, decided for standard out and standard error separately, so a run whose output is piped keeps its colour on the diagnostics still going to the terminal. The status character is `+`, `=`, `-`, `!` and `x` where the output is redirected or the console is not UTF-8, and `✔`, `=`, `○`, `!` and `✘` where it is; both carry the same five states, and the words beside them say the same thing either way. `NO_COLOR` is honoured. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Files are reported in path order rather than in whichever order the file system returned them, so two machines running one command print the same thing. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- Breaking: a run writing to `--out` reports what was written rather than what changed, `32 files written to build, 2 reformatted.`, since under `--out` every input produces an output file whether or not its content changed. A single file named on the command line says where it went, `src/A.fs was formatted and written to build/A.fs.`, where it used to say only that it was formatted or unchanged and leave the destination unmentioned. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- A run that looked at no file at all says so on standard error and exits 0, which a check used to pass over in silence: `fantomas check` on an empty folder, or on one an ignore file emptied, printed nothing and read as a green build. Formatting and checking now report this the same way, as they do everything else they both have to say. [#3416](https://github.com/fsprojects/fantomas/pull/3416)

### Removed

- Breaking: the `--profile` flag. `fantomas profile <paths>` replaces it, and a run that names the flag is refused with `'--profile' is not a Fantomas flag. 'profile' is a command: try 'fantomas profile <paths>'.` and exits 1. It was not kept working as an alias, alone among the flags that became commands: the flag wrote formatted files to disk as a side effect of measuring them and the command deliberately writes nothing, so an alias would have gone on being accepted and silently stopped writing, which is worse than a run that stops and says what to type. `--profile --check`, which was accepted and did nothing at all, no longer has anything to combine. [#3416](https://github.com/fsprojects/fantomas/pull/3416)

### Fixed

- Getting a 'no Oak node is defined for this type' error when formatting a p/invoke signature with nullability annotations. [#3414](https://github.com/fsprojects/fantomas/issues/3414)
- An `extern` declaration returning an array, such as `extern byte[] f(int options)`, lost the element type of the array and was written as ``extern `[]` f(int options)``. [#3415](https://github.com/fsprojects/fantomas/pull/3415)
- A file whose formatted output is not valid F# named that file twice in one line, `Failed to format file: A.fs : Formatting A.fs leads to invalid F# code`, with a spaced colon in the middle. [#3416](https://github.com/fsprojects/fantomas/pull/3416)
- At `--verbosity d`, a single unchanged file was reported twice in two different spellings, once as `'A.fs' was unchanged` and once as `A.fs was unchanged.` [#3416](https://github.com/fsprojects/fantomas/pull/3416)

## [8.0.0-alpha-015] - 2026-08-24

### Added

- Support for the record spread syntax introduced in F# preview, [RFC FS-1151](https://github.com/fsharp/fslang-design/pull/805). A spread can appear in a record expression, `{ ...source; Field = value }`, in an anonymous record expression, `{| ...source; Field = value |}`, and in the record representation of a type definition, `type Target = { ...Source; Field: int }`, in both implementation and signature files. [#3400](https://github.com/fsprojects/fantomas/pull/3400)
- Interpolated strings with a negative alignment, `$"{value,-10}"`, now format instead of failing with a parse error. Alignment and format specifiers keep their existing layout, so `$"{value,10:N2}"` is unaffected. [#3400](https://github.com/fsprojects/fantomas/pull/3400)
- `--json` writes one JSON document to standard out describing what the run did, instead of the usual messages, for a script or an agent that has to act on the result rather than read it. Every file the run looked at is named with a status of `formatted`, `unchanged`, `ignored`, `needs-formatting` or `error`, and a file that failed to parse carries the severity, code, message and one based position of every diagnostic. Paths are reported as they were given, relative to the `workingDirectory` the document carries once. Standard out carries the document and nothing else, so it can be piped straight into a parser, while warnings still go to standard error. Exit codes are unchanged and the document repeats the one the process ends with. Works with `--check`, and is refused alongside `--daemon`, where standard out already carries the JSON-RPC protocol. [#3412](https://github.com/fsprojects/fantomas/pull/3412)

### Changed

- Breaking: warnings and errors are written to standard error instead of standard out. Informational output stays on standard out, including `--version` and the files `--check` reports as needing formatting, so a caller can tell the tool's output apart from its diagnostics by stream. Scripts that capture standard out to detect failures need to capture standard error as well. [#3399](https://github.com/fsprojects/fantomas/pull/3399)
- Update FCS to 'Parser: recover on missing when conditions', commit d05075e098278aedcea3379159504d664628a495 [#3400](https://github.com/fsprojects/fantomas/pull/3400)
- Breaking: the `--help` page is written by Fantomas instead of by Argu. It carries the version, worked examples, what an input path may be, and links to the documentation, the F# Discord and the `llms.txt` files an LLM can read. Colours are used when the terminal supports them and dropped when standard out is redirected. `-h` is now accepted alongside `--help`. An argument error reports the complaint on standard error followed by a pointer to `--help`, where it used to print Argu's usage block. [#3402](https://github.com/fsprojects/fantomas/pull/3402)
- Breaking: a run over a single file reports the path it was given instead of only the file name, so `fantomas src/A.fs` prints `src/A.fs was formatted.` where it printed `A.fs was formatted.`. The same applies to the unchanged, ignored and failure messages. A run over several files already reported the path, so the two now agree. [#3404](https://github.com/fsprojects/fantomas/pull/3404)
- Breaking: a file that cannot be parsed is reported with the position of every diagnostic the parser produced, one MSBuild style line each, followed by a snippet of the source with two lines of context either side and a caret under the offending range. This replaces `Could not parse the file.` for a format run, the `%A` record dump and stack trace for a `--check` run, and the same `%A` dump the daemon used to hand editors. Diagnostics are ordered by position and columns are one based, matching what the F# compiler prints for the same file. [#3405](https://github.com/fsprojects/fantomas/pull/3405)
- Breaking: the messages for an input path Fantomas cannot work with are now the same whether the run formats or checks. `--check` used to report `Input path 'x' is unsupported file type` and `Input path 'x' not found` without a full stop where a format run ended both with one, and a run with no input path at all said `No input path provided.` when checking and `Input path is missing.` when formatting. Both now report `Input path 'x' is an unsupported file type.`, `Input path 'x' not found.` and `No input path provided. Call with --help for usage information.` [#3406](https://github.com/fsprojects/fantomas/pull/3406)
- Breaking: a single file that `.fantomasignore` matches is reported the same way as an ignored file found while walking a folder. `fantomas A.fs` on an ignored file printed nothing unless `--verbosity d` was given, where `fantomas ./folder` containing only that file printed `A.fs was ignored.` Both now print it. A `--check` run reports the files it ignored at detailed verbosity whether they were named directly or found in a folder, where before only a directly named file was reported. [#3406](https://github.com/fsprojects/fantomas/pull/3406)
- At detailed verbosity, a run writing to `--out` now notes a file it found already formatted, as a run formatting in place always did. Both paths decide what formatting came to in the same place, so they say the same things about it. [#3406](https://github.com/fsprojects/fantomas/pull/3406)
- Breaking: `--daemon` no longer accepts the arguments that mean nothing to a daemon. `--check`, `--out`, `--force`, `--profile`, `--json` and input paths were all accepted and then silently ignored, so `fantomas --daemon ./src` looked like it would format a folder and did not. Any of them now reports which ones were refused and exits 1 without starting. `--verbosity` is still accepted, since it sets the level the daemon logs at, and `--version` wins outright. `Fantomas.Client` launches the daemon with no other arguments, so no editor integration is affected. [#3412](https://github.com/fsprojects/fantomas/pull/3412)
- `--version` now answers whatever else is on the command line, and before any of it is validated, so it can always be used to find out what you are running. It used to be refused alongside `--daemon`, and `fantomas --version -v bogus` exited 1 without printing a version. It is also written straight to standard out instead of through the logger, so it no longer picks up the timestamp and level prefix that `--verbosity d` adds, and reads the same at any verbosity. [#3412](https://github.com/fsprojects/fantomas/pull/3412)
- Breaking: `Fantomas.Core` is no longer binary compatible with `v7`. Several discriminated unions are structs now, which changes nothing about how they are written or matched, but an assembly compiled against `v7` has to be rebuilt. [#3407](https://github.com/fsprojects/fantomas/pull/3407)
- A setting in `.editorconfig` that carries the `fsharp_` prefix but is not a Fantomas setting now warns instead of being silently ignored, and where the intent is obvious the warning names the spelling that works. This catches a misspelling such as `fsharp_multiline_brackets_style`, and catches prefixing one of the four settings editorconfig itself defines, where `fsharp_max_line_length` never applied and `max_line_length` is the one that does. Settings without the `fsharp_` prefix belong to other tools and are left alone. Every problem in one `.editorconfig` is reported together and only once per run, rather than once per formatted file, and `--verbosity d` writes out every setting the running version supports. [#3401](https://github.com/fsprojects/fantomas/pull/3401)
- `.editorconfig` keys and values are both matched without regard to case, as the editorconfig specification defines them. `FSHARP_MAX_RECORD_WIDTH` and `fsharp_experimental_elmish = True` used to be ignored. [#3401](https://github.com/fsprojects/fantomas/pull/3401)
- The daemon sends a `fantomas/configurationWarning` notification for every format request, naming the settings in the resolved configuration it could not act on, and sending an empty list when there are none so an editor can clear what it showed earlier. Additive to the JSON-RPC contract: a client that does not handle the method ignores it and keeps working. See the [Fantomas.Client changelog](https://github.com/fsprojects/fantomas/blob/main/src/Fantomas.Client/CHANGELOG.md) for the client-side API. [#3401](https://github.com/fsprojects/fantomas/pull/3401)

### Fixed

- `--verbosity` with an unrecognised value exited with code 1 and printed nothing, because the message was logged before the logger was configured. It now reports `Invalid verbosity level` on standard error. [#3399](https://github.com/fsprojects/fantomas/pull/3399)
- `--out <folder>` flattened the input tree: every file landed directly in the output folder, so two files with the same name in different subfolders silently overwrote each other. The output folder now mirrors the structure of the input folder, as the documentation already promised. [#3403](https://github.com/fsprojects/fantomas/pull/3403)
- `--out <file>` failed with `Failed to format file` and exit code 1 when the folder of the given path did not exist. Fantomas now creates it, along with the subfolders that mirroring an input folder needs. [#3403](https://github.com/fsprojects/fantomas/pull/3403)
- `--out` naming the input folder under a different spelling, such as `fantomas src --out ./src`, emptied every file it was given. The output file was opened, and therefore truncated, before the input was read. Nothing is written now until formatting has produced the text to write, which also leaves the previous output in place when formatting fails. [#3403](https://github.com/fsprojects/fantomas/pull/3403)
- `--out` pointing inside the input folder, such as `fantomas src --out src/formatted`, formatted the previous run's output again and nested it one folder deeper on every run. The output folder is left out of the input scan. [#3403](https://github.com/fsprojects/fantomas/pull/3403)
- `fantomas src/ --out src` formatted nothing and reported an empty table, where `fantomas src --out src` formatted the folder in place. A trailing separator made the two paths compare as different places, so every file below the input folder was taken for a previous run's output and skipped. The same applied to `fantomas src --out src/`. [#3406](https://github.com/fsprojects/fantomas/pull/3406)
- A file whose extension is not lowercase, such as `A.FS`, was refused as an unsupported file type, and one found while walking a folder was skipped. The extension is now compared without case, which is what a volume that ignores case, as macOS and Windows usually do, means by the same file. [#3406](https://github.com/fsprojects/fantomas/pull/3406)
- Given several input paths, a folder whose name contains a dot, such as `fantomas my.stuff src`, was taken for a file and reported as `Failed to format file`. A file with no extension was taken for a folder. Which one a path is, is now asked of the file system rather than guessed from the name. A single input path was already classified this way. [#3406](https://github.com/fsprojects/fantomas/pull/3406)
- A `.fantomasignore` pattern that cannot be matched against a path reported the raw exception, with its stack trace, through `%A`. It now names the file and the ignore file that could not be told apart, and keeps the exception for detailed verbosity. [#3406](https://github.com/fsprojects/fantomas/pull/3406)
- `--profile` reported `Line count: 0` for a file whose line endings are not the ones the platform uses, because it counted occurrences of the platform's newline rather than line breaks. A file saved with line feeds counted nothing on Windows, and one saved with carriage returns counted nothing elsewhere. [#3406](https://github.com/fsprojects/fantomas/pull/3406)
- The daemon held its JSON-RPC message loop while reading an `.editorconfig`, so a request that arrived during it was not read until that finished. It hands the loop back first now, and serves one request at a time per file so that the configuration warnings for a file still arrive in the order the requests did. [#3401](https://github.com/fsprojects/fantomas/pull/3401)
- A value that meant something to one setting decided the outcome for every other setting, because each value was tried against every parser in turn. `fsharp_max_record_width = cr` failed the whole run with `Carriage returns are not valid for F# code`; it is now reported as a value that setting does not accept. A value is only read as the type its own setting has. [#3401](https://github.com/fsprojects/fantomas/pull/3401)
- A misspelling of one of the four settings editorconfig itself defines was silently ignored, where a misspelling of a `fsharp_` setting was reported. `max_line_lenght = 100` now says so. Only names within two edits of a setting Fantomas has are read this way, so settings belonging to other tools, `indent_style` among them, stay silent. [#3401](https://github.com/fsprojects/fantomas/pull/3401)
- A negative number was accepted for any setting that takes one, so `fsharp_max_record_width = -5` formatted to nonsense widths without saying anything. It is now reported like any other value the setting does not accept. [#3401](https://github.com/fsprojects/fantomas/pull/3401)

## [8.0.0-alpha-014] - 2026-08-20

### Changed

- Bump `StreamJsonRpc` to `2.25.29`. This clears the NuGet vulnerability warnings coming from the transitive `MessagePack` and `Nerdbank.MessagePack` dependencies. [#3393](https://github.com/fsprojects/fantomas/pull/3393)
- Breaking: `Expr.Chain` is redesigned around a head, a list of `ChainSegment` and a `ChainTerminal`. `Expr.DotLambda`, `Expr.DotIndexedGet`, `Expr.AppLongIdentAndSingleParenArg` and `Expr.NestedIndexWithoutDot` are removed, and a dotted long identifier now yields `Expr.Chain` instead of `Expr.OptVar` in expression position. See the [upgrade guide](https://fsprojects.github.io/fantomas/docs/end-users/UpgradeGuide.html) for how to migrate. [#3385](https://github.com/fsprojects/fantomas/pull/3385)
- Chains are laid out by a documented set of rules, written up in full under [Chains](https://fsprojects.github.io/fantomas/docs/end-users/Chains.html). They are a proposal for the F# style guide and may still change. A chain that fits on one line is left alone. When one has to break, only a call claims a line of its own and plain property access rides along in front of it, where a comment between the steps previously put every step on its own line. A long run of property access now wraps into balanced lines instead of overflowing the margin. [#3385](https://github.com/fsprojects/fantomas/pull/3385)
- With `fsharp_multi_line_lambda_closing_newline = false` (the default), a match lambda argument keeps `function` beside the `(` when the call is reached through a dot, matching what a call without a receiver already did. [#3385](https://github.com/fsprojects/fantomas/pull/3385)
- With `fsharp_multi_line_lambda_closing_newline = true`, a lambda argument whose opening line does not fit moves onto its own line instead of hanging its parameters under the opening parenthesis. This applies to calls with and without a receiver. [#3385](https://github.com/fsprojects/fantomas/pull/3385)
- Added `InvariantViolationException`, raised when Fantomas reaches a state its own model says is impossible. It derives from `FormatException`, carries the source range of the construct involved, and points at the issue tracker. [#3385](https://github.com/fsprojects/fantomas/pull/3385)

### Fixed

- CLI refuses to format files containing IWSAM types (warning 3535 fails output validation). [#3396](https://github.com/fsprojects/fantomas/issues/3396)
- A space was added before the parenthesis of a call inside a `_.` shorthand lambda when `fsharp_space_before_uppercase_invocation` was enabled, producing code that does not compile. [#3364](https://github.com/fsprojects/fantomas/issues/3364)

## [8.0.0-alpha-013] - 2026-08-19

### Changed

- Improved formatting performance. Measured against `7.0.3`, formatting a 2937 line file is roughly 1.5 times faster and allocates around 38% less memory, depending on hardware; part of that speedup is the move to `net10.0` rather than this change. The larger figures first reported here, 1.5 to 2 times faster and around 65% less memory, were measured against `main` at the time, which had drifted well past `7.0.3`, so they describe what this change did to the branch rather than what `v8` does for someone upgrading. [#3388](https://github.com/fsprojects/fantomas/pull/3388)
- `ServerGarbageCollection` is now set on the command line tool's own project file. It was already reaching the tool through `Directory.Build.props`, which has set it for every project in the repository since `v6`, so nothing about how the tool runs changed here. An earlier version of this entry claimed Server GC was new in `v8`; it is not, and `v7` shipped with it too. [#3388](https://github.com/fsprojects/fantomas/pull/3388)

## [8.0.0-alpha-012] - 2026-04-16

### Changed

- Bump `FSharp.Core` to `10.0.100`. [#3353](https://github.com/fsprojects/fantomas/pull/3353)

### Fixed

- Chained `?` operator accesses (e.g. `x?a("")?b(t)`) no longer add a space before parenthesised arguments, which previously changed how the next `?member` was parsed. Detected during AST→Oak transformation and represented as a new `Expr.DynamicChain` node so the printer can keep the chain tight; lone `?` calls still respect `SpaceBefore(Upper|Lower)caseInvocation`. [#3159](https://github.com/fsprojects/fantomas/issues/3159)

## [8.0.0-alpha-011] - 2026-04-15

### Fixed

- Unicode strings with combining characters caused incorrect column tracking, leading to wrong indentation decisions. [#2945](https://github.com/fsprojects/fantomas/issues/2945)

## [8.0.0-alpha-010] - 2026-04-15

### Fixed

- Struct constructor with unparenthesized parameter incorrectly renamed, causing a compile error. [#3349](https://github.com/fsprojects/fantomas/issues/3349)

## [8.0.0-alpha-009] - 2026-04-03

### Fixed

- Comment without code after it in the current scope should retain their "parent" indentation. [#2286](https://github.com/fsprojects/fantomas/issues/2286)
- Code comment after expression is assigned to parenthesis. [#1864](https://github.com/fsprojects/fantomas/issues/1864)
- Misaligned comment in MultiLineBlockBracket. [#1716](https://github.com/fsprojects/fantomas/issues/1716)
- Comment unindented after DU cases. [#2606](https://github.com/fsprojects/fantomas/issues/2606)
- Comment on last match case has wrong indentation. [#2653](https://github.com/fsprojects/fantomas/issues/2653)
- Commented line inside of record should be indented at the same level as the fields [#2482](https://github.com/fsprojects/fantomas/issues/2482)
- Unindentation of comment before end of computation expression. [#2476](https://github.com/fsprojects/fantomas/issues/2476)
- Comments lost the indented after formatting. [#2362](https://github.com/fsprojects/fantomas/issues/2362)
- Comments can be lost or shifted when at the end of expressions. [#932](https://github.com/fsprojects/fantomas/issues/932)
- Should not move the starting point of a single-line comment. [#1233](https://github.com/fsprojects/fantomas/issues/1233)

## [8.0.0-alpha-008] - 2026-03-25

### Added

- Support for `#elif` preprocessor directive. [#3268](https://github.com/fsprojects/fantomas/issues/3268)

### Fixed

- Multiline `val` body in signature files was not indented correctly. [#3269](https://github.com/fsprojects/fantomas/pull/3269)
- `///` doc comment without associated declaration (e.g. at end of file) was duplicated when formatting. [#2499](https://github.com/fsprojects/fantomas/issues/2499)
- NamedIndexedPropertySet with two SynLongIdent removed space. [#3273](https://github.com/fsprojects/fantomas/issues/3273)
- `%%` (double-percent) infix operator moved to new line, producing invalid F#. [#2107](https://github.com/fsprojects/fantomas/issues/2107)
- Indentation warning when formatting `match` with long anonymous record discriminant. [#1903](https://github.com/fsprojects/fantomas/issues/1903)
- Index-without-dot with variable key followed by unit arguments added spurious spaces, e.g. `dict[key] () ()` became `dict [ key ] () ()`. [#2519](https://github.com/fsprojects/fantomas/issues/2519)
- Open-ended expressions (lambda, if-then-else, match, ...) in non-last positions of infix, tuple, list/array, and record expressions now stay multiline to preserve semantics. [#3279](https://github.com/fsprojects/fantomas/issues/3279)
- Lambda in tuple in list on single line changes code meaning. [#3278](https://github.com/fsprojects/fantomas/issues/3278)
- Custom operator applied to lambda collapses to single line changing semantics. [#3274](https://github.com/fsprojects/fantomas/issues/3274)
- Unrecognized `.editorconfig` property values now emit a warning to stderr instead of being silently ignored. [#1236](https://github.com/fsprojects/fantomas/issues/1236)

## [8.0.0-alpha-007] - 2026-03-10

### Fixed

- `#nowarn` in arbitrary places produces a parsing failure. [#3263](https://github.com/fsprojects/fantomas/issues/3263)

### Changed

- Update FCS to 'Treat warn directives as trivia', commit ab1f6ceaaec997d2854ac1c07a6c0f107675d95c [#3263](https://github.com/fsprojects/fantomas/issues/3263)

## [8.0.0-alpha-006] - 2026-03-09

### Fixed

- Space between uppercase function name and uppercase parameter was dropped. [#3264](https://github.com/fsprojects/fantomas/pull/3264)

## [8.0.0-alpha-005] - 2026-03-09

### Fixed

- Closing `>` in nested multiline generic type applications violates offside rule. [#3243](https://github.com/fsprojects/fantomas/issues/3243)
- Index-without-dot syntax followed by application arguments was inconsistently formatted. [#3259](https://github.com/fsprojects/fantomas/pull/3259)

## [8.0.0-alpha-004] - 2026-03-07

### Changed

- Improved error message when conditional compilation directives produce invalid syntax for some define combinations. [#563](https://github.com/fsprojects/fantomas/issues/563)

### Fixed

- Lambda in non-last record field is now parenthesized when record is collapsed to single line to avoid producing invalid code. [#3246](https://github.com/fsprojects/fantomas/issues/3246)
- `fsharp_newline_before_multiline_computation_expression = false` no longer produces invalid code when the CE builder's argument list wraps to multiple lines. [#3155](https://github.com/fsprojects/fantomas/issues/3155)

## [8.0.0-alpha-003] - 2026-03-03

### Fixed

- End of line comments after infix operators are preserved correctly. [#2287](https://github.com/fsprojects/fantomas/issues/2287)
- Lambda closing parenthesis in chained method calls is no longer placed on its own line when `MultiLineLambdaClosingNewline` is enabled. [#2553](https://github.com/fsprojects/fantomas/issues/2553)
- Long `&` (AND) patterns now break across multiple lines to respect max line length. [#1780](https://github.com/fsprojects/fantomas/issues/1780)
- Empty array with trivia inside now has correct indentation in Stroustrup style. [#3098](https://github.com/fsprojects/fantomas/issues/3098)
- Multiline function type inside parentheses gets extra indentation to avoid compiler error. [#3043](https://github.com/fsprojects/fantomas/issues/3043)
- Trivia around paren lambda with conditional compilation no longer causes merge error. [#2844](https://github.com/fsprojects/fantomas/issues/2844)
- Type app closing angle bracket padded by previous expression length. [#3179](https://github.com/fsprojects/fantomas/issues/3179)
- Dynamic operator on result of qualified function call causes formatting error. [#3135](https://github.com/fsprojects/fantomas/issues/3135)
- Long delegate type with generic args no longer breaks around arrow. [#2468](https://github.com/fsprojects/fantomas/issues/2468)
- Idempotency problem when formatting NUnit Assert.That with lambda argument. [#1740](https://github.com/fsprojects/fantomas/issues/1740)
- Comment between lines of no-break infix expression no longer loses indentation. [#2944](https://github.com/fsprojects/fantomas/issues/2944)
- Hash directives around access modifier in module declaration no longer lose indentation. [#3188](https://github.com/fsprojects/fantomas/issues/3188)

## [8.0.0-alpha-002] - 2025-12-15

### Added

- `CodeFormatter.FormatASTAsync(ast, config, source)`, beside the existing `FormatASTAsync(ast, source)`, so a syntax tree can be formatted with both a configuration and the source its trivia comes from. [#3207](https://github.com/fsprojects/fantomas/pull/3207)

### Changed

- Breaking: change default of MultilineBracketStyle from Cramped to Aligned. [#3200](https://github.com/fsprojects/fantomas/issues/3200)

## [8.0.0-alpha-001] - 2025-12-12

### Changed

- Update FCS to 'Remove LetOrUseKeyword from SynExprLetOrUseTrivia', commit 43932b4c7984d6562e91e5f1484868cd4f5befcf [#3167](https://github.com/fsprojects/fantomas/pull/3167)
- `let!` and `use!` answer to `fsharp_max_value_binding_width`, as `let` and `use` always did, so a binding whose right-hand side is wider than that setting breaks after the `=` instead of holding one line up to the page width. The two of them were printed by a branch of their own that consulted the page width and nothing else, and the FCS update above is what let that branch go: once the parser stopped carrying the leading keyword in `SynExprLetOrUseTrivia`, a `let!` was built the way a `let` is and could be printed by the same code, which took three cases of `ComputationExpressionStatement` down to one. On default settings the two widths are 80 and 120, so a line of 110 characters carrying a body of 86 moves where it used to stay put. Code written in computation expressions is where this is felt. [#3167](https://github.com/fsprojects/fantomas/pull/3167)

## [7.0.6] - 2026-08-19

### Fixed

- Formatting multiple files at once could place comments against the wrong node. [#3391](https://github.com/fsprojects/fantomas/issues/3391)

## [7.0.5] - 2025-12-06

### Fixed

- Fixed automated GitHub releases. [#3205](https://github.com/fsprojects/fantomas/pull/3205)

## [7.0.4] - 2025-12-05

### Changed

- Add trusted publishing. [#3204](https://github.com/fsprojects/fantomas/pull/3204)

## [7.0.3] - 2025-07-04

### Fixed

- Application in indexed set should not be multiline. [#1999](https://github.com/fsprojects/fantomas/issues/1999)

## [7.0.2] - 2025-05-27

### Changed

- Print version at beginning of execution when detailed verbosity is set. [3148](https://github.com/fsprojects/fantomas/issues/3148)

### Fixed

- Anonymous records in interpolated strings. [#3162](https://github.com/fsprojects/fantomas/issues/3162)
- Preserve backticks in active pattern idents. [#3126](https://github.com/fsprojects/fantomas/issues/3126)
- New lines are added after comment in measure type. [#3145](https://github.com/fsprojects/fantomas/issues/3145)
- Idempotency problem with comments in applications on lambda expressions. [#3128](https://github.com/fsprojects/fantomas/issues/3128)

## [7.0.1] - 2025-02-21

### Fixed

- Add missing 'MultilineBracketStyle' in the returned configuration JSON. [#3151](https://github.com/fsprojects/fantomas/issues/3151)

## [7.0.0] - 2025-01-10

### Changed

- Stable release.

## [7.0.0-beta-001] - 2024-12-30

### Changed

- Stable API of v7, no more breaking changes going forward.

## [7.0.0-alpha-004] - 2024-12-12

### Fixed

- (Empty/NoEmpty)-bodied named computation expression produces inconsistent formatting. [#3140](https://github.com/fsprojects/fantomas/issues/3140)

## [7.0.0-alpha-003] - 2024-11-29

### Removed

- setting `MaxDotGetExpressionWidth`. [#3138](https://github.com/fsprojects/fantomas/pull/3138)

## [7.0.0-alpha-002] - 2024-11-02

### Changed

- Unary operators: inconsistent formatting when arg is literal vs variable. [#3131](https://github.com/fsprojects/fantomas/issues/3131)

## [7.0.0-alpha-001] - 2024-09-16

### Added

- Add initial support for Nullness syntax. [#3118](https://github.com/fsprojects/fantomas/pull/3118)

### Changed

- Update FCS to 'Add trivia to Nullness nodes in SyntaxTree', commit 836d4e0603442d6053c8d439993a022501cae494 [#3118](https://github.com/fsprojects/fantomas/pull/3118)

## [6.3.16] - 2024-10-29

### Fixed

- Idempotency problem when calling multi-line discriminated union with generic type parameter. [#3132](https://github.com/fsprojects/fantomas/issues/3132)

## [6.3.15] - 2024-09-14

### Fixed

- Non needed parentheses are added around lambda call from tuple/members. [#3082](https://github.com/fsprojects/fantomas/issues/3082)

## [6.3.14] - 2024-09-14

### Fixed

- Idempotency problem when \_.Property shorthand with record value. [#3120](https://github.com/fsprojects/fantomas/issues/3120)

## [6.3.13] - 2024-09-10

### Fixed

- Idempotency problem when adding members to a single case union without a pipe [#3102](https://github.com/fsprojects/fantomas/issues/3102)

## [6.3.12] - 2024-09-05

### Fixed

- Fantomas deletes attributes from getters. [#3114](https://github.com/fsprojects/fantomas/issues/3114)

## [6.3.11] - 2024-08-16

### Fixed

- F# Range Operator (\.\.) with negative numbers produces invalid F# code and idempotent. [#3105](https://github.com/fsprojects/fantomas/issues/3105)

## [6.3.10] - 2024-07-12

### Changed

- Update FCS to 'Allow ParsedHashDirectives to take non string arguments', commit 836d4e0603442d6053c8d439993a022501cae494 [#3096](https://github.com/fsprojects/fantomas/pull/3096)

### Fixed

- Regression with dot lambda args being pushed out too far. [#3097](https://github.com/fsprojects/fantomas/issues/3097)

## [6.3.9] - 2024-06-10

### Fixed

- Invalid location of comma when using named parameters for a class. [#2865](https://github.com/fsprojects/fantomas/issues/2865)

## [6.3.8] - 2024-06-06

### Fixed

- Fix loss of tuple type annotation without parens. [#2942](https://github.com/fsprojects/fantomas/issues/2942)
- Fix precedence change of `||>` due to inserted newline. [#2866](https://github.com/fsprojects/fantomas/issues/2866)

## [6.3.7] - 2024-06-01

### Fixed

- Fix case determination issue with ExprAppNode and ExprParenNode. [#2998](https://github.com/fsprojects/fantomas/issues/2998)

## [6.3.6] - 2024-06-01

### Fixed

- Fix case determination issue with ExprAppSingleParenArgNode. [#3088](https://github.com/fsprojects/fantomas/issues/3088)

## [6.3.5] - 2024-05-30

### Fixed

- Idempotency problem when \_.Property shorthand. [#3050](https://github.com/fsprojects/fantomas/issues/3050)

## [6.3.4] - 2024-04-16

### Fixed

- Regression: An empty line or comment at the end of a list breaks Stroustrup formatting. [#3079](https://github.com/fsprojects/fantomas/issues/3079)

## [6.3.3] - 2024-04-12

### Fixed

- FormatASTAsync loses single quotes for characters. [#3076](https://github.com/fsprojects/fantomas/issues/3076)

## [6.3.2] - 2024-04-12

### Changed

- Update FCS to 'Add SynExprSequentialTrivia', commit 050271d631956a4e0d0484a583d38236b727a46d [#3075](https://github.com/fsprojects/fantomas/pull/3075)

### Fixed

- Fantomas corrupts an explicit constructor with then clause. [#3074](https://github.com/fsprojects/fantomas/issues/3074)

## [6.3.1] - 2024-03-30

### Fixed

- HashDirective before closing `]`. [#3070](https://github.com/fsprojects/fantomas/issues/3070)

## [6.3.0] - 2024-03-15

### Changed

- Stable release of 6.3

## [6.3.0-beta-001] - 2024-03-07

### Changed

- Release candidate of 6.3

## [6.3.0-alpha-008] - 2024-03-01

### Changed

- Update FCS to 'Fix range start of INTERP_STRING_PART', commit 1da032a64321c77782e8d125afd3bf29863c3d9c [#3052](https://github.com/fsprojects/fantomas/pull/3052)

### Fixed

- Equals sign should only be on same line if last tuple is multiline. [#3040](https://github.com/fsprojects/fantomas/issues/3040)
- Return type should go on next line. [#3041](https://github.com/fsprojects/fantomas/issues/3041)
- Fantomas does not support extended interpolated strings [#3012](https://github.com/fsprojects/fantomas/issues/3012)

## [6.3.0-alpha-007] - 2024-01-27

### Changed

- Update FCS to 'Parser: parse primary ctor params as normal patterns', commit e2496896c128ccfde33c92f45bbe0d2aa738873a [#3034](https://github.com/fsprojects/fantomas/pull/3034)
- Multiline secondary constructor. [#3037](https://github.com/fsprojects/fantomas/issues/3037) [style guide](https://github.com/dotnet/docs/pull/39096)

## [6.3.0-alpha-006] - 2024-01-09

### Changed

- Aligned bracket style in anonymous record is not respected. [#2706](https://github.com/fsprojects/fantomas/issues/2706) [style guide](https://github.com/fsharp/fslang-design/issues/756)

## [6.3.0-alpha-005] - 2023-12-22

### Changed

- Turn on strict indentation in the lexer in Fantomas.FCS. [#3014](https://github.com/fsprojects/fantomas/pull/3014)

### Fixed

- Unmatched '{' error when formatting the code. [#3017](https://github.com/fsprojects/fantomas/issues/3017)
- Comment lost after named pat pair. [#2953](https://github.com/fsprojects/fantomas/issues/2953)
- Fix accidental treatment of old flags as folder args. [#2854](https://github.com/fsprojects/fantomas/issues/2854)
- Fix removal of first character in output file name. [#3025](https://github.com/fsprojects/fantomas/pull/3025)

## [6.3.0-alpha-004] - 2023-12-06

### Fixed

- Process is reserved keyword. [#2996](https://github.com/fsprojects/fantomas/issues/2996)
- Always yield list items on separate lines if a conditional is present. [#2972](https://github.com/fsprojects/fantomas/issues/2972)
- Trivia after mutable keyword is missing. [#3005](https://github.com/fsprojects/fantomas/issues/3005)
- Formatting can depend on cursor position. [#3007](https://github.com/fsprojects/fantomas/issues/3007)

### Changed

- Update FCS to 'Parser: recover on unfinished record decls, fix field ranges ', commit ee4a810ffe9e984e2ec8c55a9cb6d1c6631dd0b3 [#3006](https://github.com/fsprojects/fantomas/pull/3006)

## [6.3.0-alpha-003] - 2023-11-15

### Fixed

- Reformatting code with flexible type syntax remove hash symbol. [#2984](https://github.com/fsprojects/fantomas/issues/2984)

## [6.3.0-alpha-002] - 2023-11-07

### Changed

- Update FCS to 'Bugfix for underscore dot lambda: Forbidding expressions not based on the implied \_ arg', commit f42bdae84727fc251a6e570c2f1c47a3deffe215

### Added

- Add support for `while!`. [#2977](https://github.com/fsprojects/fantomas/pull/2977)

## [6.3.0-alpha-001] - 2023-11-03

### Changed

- Remove blank line between type extension. [#2970](https://github.com/fsprojects/fantomas/pull/2970)
- ExperimentalKeepIndentInBranch should fire when first branch was all on one line. [#2973](https://github.com/fsprojects/fantomas/issues/2973)
- Style for empty class. [#2976](https://github.com/fsprojects/fantomas/pull/2976)

## [6.2.3] - 2023-11-02

### Fixed

- Crash when trying to format indexed property with three arguments. [#2971](https://github.com/fsprojects/fantomas/issues/2971)

## [6.2.2] - 2023-10-18

### Fixed

- Space before should not be introduced for index expression. [#2965](https://github.com/fsprojects/fantomas/issues/2965)

## [6.2.1] - 2023-09-18

### Fixed

- Backticks in optional parameter gets removed [#2954](https://github.com/fsprojects/fantomas/issues/2954)
- Ticks in namespace are lost [#2959](https://github.com/fsprojects/fantomas/issues/2959)

## [6.2.0] - 2023-08-29

### Changed

- Update FCS to 'Included get,set in range of AutoProperty', commit d508186f510681d1261291474e3f9f25485999a8
- Update FCS to 'Add a Paren case to SynRationalConst', commit 97a5b6584b54707e3e8541fe758e1aa22132a8fe

### Added

- Initial support for `SynExpr.DotLambda` [#2920](https://github.com/fsprojects/fantomas/pull/2920) (See [dotnet/fsharp#13907](https://github.com/dotnet/fsharp/pull/13907))
- Initial support for `SynType.Intersection` [#2920](https://github.com/fsprojects/fantomas/pull/2920) (See [dotnet/fsharp#15413](https://github.com/dotnet/fsharp/pull/15413))

### Fixed

- Comment no longer attached to autoproperty. [#2948](https://github.com/fsprojects/fantomas/issues/2948)
- `begin`/`end` are replaced with parens. [#2368](https://github.com/fsprojects/fantomas/issues/2368)
- Block comment in Rational between lparen and numerator is moved before lparen. [#2930](https://github.com/fsprojects/fantomas/issues/2930)
- Block comment in Rational between / and denominator is moved before /. [#2932](https://github.com/fsprojects/fantomas/issues/2932)
- Block comment in Rational between denominator and rparen is moved behind rparen. [#2933](https://github.com/fsprojects/fantomas/issues/2933)

## [6.1.3] - 2023-08-25

### Changed

- Update FCS to 'Add some more ranges to SynMeasure for tooling support', commit 6ed38fcb360a0015828973b1f32cd2ea6b58c6ad

### Fixed

- Block comment in Rational between numerator and `/` is lost. [#2931](https://github.com/fsprojects/fantomas/issues/2931)
- Block comment between `^-` and exponent in SynMeasure.Power is lost. [#2937](https://github.com/fsprojects/fantomas/issues/2937)
- Block comment between measure1 and / is moved between / and measure2 in SynMeasure.Divide. [#2934](https://github.com/fsprojects/fantomas/issues/2934)
- Block comment between measure1 and - is moved between - and measure2 in SynMeasure.Product. [#2935](https://github.com/fsprojects/fantomas/issues/2935)
- Block comment between ^ and exponent in SynMeasure.Power is lost. [#2936](https://github.com/fsprojects/fantomas/issues/2936)
- Opening parens make unstable/incorrect indentation for an Enum wrapping a record. [#2943](https://github.com/fsprojects/fantomas/issues/2943)

## [6.1.2] - 2023-07-23

### Changed

- Update FCS to 'Add trivia information to SynConst.Measure', commit 7b5e12842d673b7daa467e0091378bf4acc95e4f

### Fixed

- Left out lhs in SynMeasure.Divide should not be restored as SynMeasure.One. [#2926](https://github.com/fsprojects/fantomas/issues/2926)
- Block comments in measure are lost or restored twice and in wrong place. [#2927](https://github.com/fsprojects/fantomas/issues/2927)

## [6.1.1] - 2023-06-29

### Changed

- Update FCS to 'Remove unused open in SyntaxTree.fs', commit 9c8b4192966e6554adc5dcc8973f2a23c8fa2722

## [6.1.0] - 2023-06-28

### Fixed

- Additional newline for interface in object expression. [#2914](https://github.com/fsprojects/fantomas/issues/2914)

## [6.1.0-alpha-006] - 2023-06-20

### Fixed

- Contains fixes of 6.0.8

## [6.1.0-alpha-005] - 2023-06-20

### Fixed

- Contains fixes of 6.0.7

## [6.1.0-alpha-004] - 2023-06-19

### Fixed

- Contains fixes of 6.0.6

## [6.1.0-alpha-003] - 2023-06-02

### Changed

- Rename `namespace FSharp.Compiler` to `namespace Fantomas.FCS` for `Fantomas.FCS`. [#2894](https://github.com/fsprojects/fantomas/pull/2894)

## [6.1.0-alpha-002] - 2023-05-02

### Changed

- Enrich transformed Oak. [#2869](https://github.com/fsprojects/fantomas/pull/2869)

## [6.1.0-alpha-001] - 2023-05-02

### Added

- TransformAST in CodeFormatter. [#2868](https://github.com/fsprojects/fantomas/pull/2868)

## [6.0.8] - 2023-06-20

### Fixed

- Inline keyword is missing in property [#2908](https://github.com/fsprojects/fantomas/issues/2908)

## [6.0.7] - 2023-06-20

### Fixed

- Private keyword is lost from getter with unit. [#2906](https://github.com/fsprojects/fantomas/issues/2906)

## [6.0.6] - 2023-06-19

### Fixed

- Setter is also private. [#2902](https://github.com/fsprojects/fantomas/issues/2902)

## [6.0.5] - 2023-06-06

### Fixed

- Idempotency problem when reformatting type declaration with large when clause. [#2896](https://github.com/fsprojects/fantomas/issues/2896)

## [6.0.4] - 2023-06-02

### Changed

- Update FCS to 'Prototype signature files for lex files', commit 5b74995780a0e9d24a5db025e68b31e6d910f71f

### Fixed

- Missing space before arrow. [#2888](https://github.com/fsprojects/fantomas/issues/2888)
- Cons pattern in let bindings is converted to invalid code. [#1996](https://github.com/fsprojects/fantomas/issues/1996)
- Trivia after infix operator is not restored correctly. [#2887](https://github.com/fsprojects/fantomas/issues/2887)

## [6.0.3] - 2023-05-14

### Fixed

- Preserves quotes around type parameter names. [#2875](https://github.com/fsprojects/fantomas/issues/2875)
- Additional whitespace for LineCommentAfterSourceCode when last character is a `,`. [#2589](https://github.com/fsprojects/fantomas/issues/2589)
- Tupled parameter wrapped in conditional directive. [#2877](https://github.com/fsprojects/fantomas/issues/2877)

### Changed

- Update FCS to 'Add commas to tuple pat and simple pats', commit e267bb9f8d590feed1b94b469d78cfce61afecad

## [6.0.2] - 2023-05-05

### Fixed

- Incorrect indentation of compiler-conditional accessibility modifier for module definition. [#2867](https://github.com/fsprojects/fantomas/issues/2867)
- Comment above the record bracket beaks formatting when MultilineBracketStyle is Stroustrup. [#2871](https://github.com/fsprojects/fantomas/issues/2871)

## [6.0.1] - 2023-04-19

### Fixed

- Invalid code: moved line comment. [#2847](https://github.com/fsprojects/fantomas/issues/2847)

## [6.0.0] - 2023-04-13

### Fixed

- Trivia of ParseOak is not processed. [#2834](https://github.com/fsprojects/fantomas/issues/2834)

## [6.0.0-beta-001] - 2023-04-05

### Fixed

- If then expression inside object instantiation breaks when formatted. [#2819](https://github.com/fsprojects/fantomas/pull/2819)
- fsharp_space_before_colon not honored for return type info of explicit get, set. [#2825](https://github.com/fsprojects/fantomas/pull/2825)
- Fantomas is trying to format the input multiple times due to the detection of multiple defines. [#2822](https://github.com/fsprojects/fantomas/pull/2822)

### Changed

- Update FCS to 'Add parser recovery for incomplete named pat pair', commit ba6647ebf5b94823c4d6fafd1e7d5f806d915ee0

## [6.0.0-alpha-010] - 2023-04-03

### Fixed

- Fix a performance regression. [#2820](https://github.com/fsprojects/fantomas/pull/2820)

## [6.0.0-alpha-009] - 2023-03-31

### Fixed

- Adding space after prefix operator breaks code. [#2796](https://github.com/fsprojects/fantomas/issues/2796)
- Idempotency problem when comment after pattern match arrow and Stroustrup. [#2806](https://github.com/fsprojects/fantomas/issues/2806)

## [6.0.0-alpha-008] - 2023-03-27

### Fixed

- Nested multiline record with indent_size = 2. [#2801](https://github.com/fsprojects/fantomas/issues/2801)
- Idempotency problem when comment after opening brace in inherit record. [#2803](https://github.com/fsprojects/fantomas/issues/2803)

## [6.0.0-alpha-007] - 2023-03-27

### Changed

- `CodeFormatter.FormatASTAsync` returns a string. [#2799](https://github.com/fsprojects/fantomas/pull/2799)
- Cursor with defines. [#2774](https://github.com/fsprojects/fantomas/pull/2774)

### Removed

- Strict mode. [#2798](https://github.com/fsprojects/fantomas/pull/2798)

## [6.0.0-alpha-006] - 2023-03-17

### Fixed

- Record member declarations can break with Stroustrup enabled. [#2787](https://github.com/fsprojects/fantomas/issues/2787)

### Changed

- Add `fsharp_experimental_elmish` setting. [#2795](https://github.com/fsprojects/fantomas/pull/2795)

## [6.0.0-alpha-005] - 2023-02-24

### Changed

- Fix handling of AppExpr with a single stroustrup record. [#2747](https://github.com/fsprojects/fantomas/pull/2747)
- Inconsistent styling when using Stroustrup with or without member attach to record creation. [#2652](https://github.com/fsprojects/fantomas/issues/2652)

## [6.0.0-alpha-004] - 2023-02-22

### Changed

- Always process folder recursive. [#2768](https://github.com/fsprojects/fantomas/issues/2768)
- Revisit --profile flag. [#2751](https://github.com/fsprojects/fantomas/issues/2751)

### Fixed

- Don't hook up SerilogTraceListener in FantomasDaemon. [#2777](https://github.com/fsprojects/fantomas/pull/2777)

## [6.0.0-alpha-003] - 2023-02-04

### Changed

- Splitting ExperimentalStroustrupStyle to separate settings. [#2276](https://github.com/fsprojects/fantomas/issues/2276)
- Remove F# option from public API. [#2759](https://github.com/fsprojects/fantomas/pull/2759)
- Naive parallel formatting implementation. [#2717](https://github.com/fsprojects/fantomas/pull/2717)
- Add separate CodeFormatter.FormatDocumentAsync overloads with cursor and config. [#2763](https://github.com/fsprojects/fantomas/pull/2763)

## [6.0.0-alpha-002] - 2023-02-01

### Changed

- Update output for copy-and-update expression for Stroustrup. [#2748](https://github.com/fsprojects/fantomas/pull/2748)
- Drop Experimental prefix from ExperimentalStroustrup. [#2755](https://github.com/fsprojects/fantomas/pull/2755)
- Expose initial Oak API. [#2758](https://github.com/fsprojects/fantomas/pull/2758)

## [6.0.0-alpha-001] - 2023-01-24

### Changed

- Add `--verbosity` flag. [#2693](https://github.com/fsprojects/fantomas/pull/2693)
- Sunset MultilineBlockBracketsOnSameColumn & ExperimentalStroustrupStyle. [#2710](https://github.com/fsprojects/fantomas/issues/2710)
- Move FormatConfig into Fantomas.Core namespace. [#2736](https://github.com/fsprojects/fantomas/pull/2736)
- Initial cursor API. [#2739](https://github.com/fsprojects/fantomas/pull/2739)

## [5.2.4] - 2023-03-17

### Fixed

- Idempotency problem with module abbreviation in signature file. [#2792](https://github.com/fsprojects/fantomas/issues/2792)

### Changed

- Update FCS to 'Fix range for ModuleAbbrev...', commit 62dfce601573f44779b9c890e8944826f5ccfef0

## [5.2.3] - 2023-03-06

### Fixed

- Duplicate newline in else if. [#2752](https://github.com/fsprojects/fantomas/issues/2752)
- Try-with expression with long when guard - when breaking line, add a double indent when the indent_size is lower than the default 4 spaces. [#2784](https://github.com/fsprojects/fantomas/issues/2784)

## [5.2.2] - 2023-02-18

### Fixed

- Fixes comma breaking with lambda in tuple. [#2771](https://github.com/fsprojects/fantomas/issues/2771)

## [5.2.1] - 2023-02-04

### Fixed

- Conditional defines around selfIdentifier in implicit type constructor. [#2733](https://github.com/fsprojects/fantomas/issues/2733)
- Insert extra spaces around index between method calling and member variable accessing. [#2760](https://github.com/fsprojects/fantomas/issues/2760)
- Exception caused by long line over 80 characters including method calling and member indexing. [#2761](https://github.com/fsprojects/fantomas/issues/2761)

### Changed

- Update FCS to 'Add SynMemberDefnImplicitCtorTrivia', commit 924a64e8e40c840f05fbe7113796f267dd603282

## [5.2.0] - 2023-01-19

### Fixed

- Optional constructor arguments are lost. [#2718](https://github.com/fsprojects/fantomas/issues/2718)
- Bad format result with SynExpr.DotSet. [#2000](https://github.com/fsprojects/fantomas/issues/2000)
- Empty nested module. [#2721](https://github.com/fsprojects/fantomas/issues/2721)
- Optional parameter lost backticks. [#2731](https://github.com/fsprojects/fantomas/issues/2731)

## [5.2.0-alpha-012] - 2023-01-14

### Fixed

- Trivia before open statement is not preserved. [#2704](https://github.com/fsprojects/fantomas/issues/2704)
- Type app identifier is considered as an expression. [#2705](https://github.com/fsprojects/fantomas/issues/2705)
- Subsequent identifier links in chain should be on the same line. [#2712](https://github.com/fsprojects/fantomas/issues/2712)
- Delegate with many parameters result in a compilation error. [#1514](https://github.com/fsprojects/fantomas/issues/1514)
- MultiLineLambdaClosingNewline + ExperimentalStroustrupStyle is not displaying very well for some use cases. [#2378](https://github.com/fsprojects/fantomas/issues/2378)

## [5.2.0-alpha-011] - 2023-01-12

### Fixed

- Stroustrup: Two lists given directly as parameters, break code [#2681](https://github.com/fsprojects/fantomas/issues/2681)
- fsharp_experimental_stroustrup_style=true breaks on types with nested anonymous records. [#2413](https://github.com/fsprojects/fantomas/issues/2413)
- Stroustrup style breaks on nested records. [#2587](https://github.com/fsprojects/fantomas/issues/2587)
- Unit is lost inside dot get chain. [#2683](https://github.com/fsprojects/fantomas/issues/2683)
- Piped multiline application is indented too far. [#2682](https://github.com/fsprojects/fantomas/issues/2682)
- Comment not assigned to first parameter in constructor. [#2692](https://github.com/fsprojects/fantomas/issues/2692)
- Stroustrup: Type alias for anonymous record type. [#2179](https://github.com/fsprojects/fantomas/issues/2179)
- Space before lambda should not occur in chain. [#2685](https://github.com/fsprojects/fantomas/issues/2685)
- Trivia inside chained lambda is not restored correctly. [#2686](https://github.com/fsprojects/fantomas/issues/2686)
- SpaceBeforeUppercaseInvocation not respected in TypeApp DotGet. [#2700](https://github.com/fsprojects/fantomas/issues/2700)

## [5.2.0-alpha-010] - 2022-12-30

### Fixed

- Conditional compilation of a declaration is lost. [#640](https://github.com/fsprojects/fantomas/issues/640)
- Block comment is not assigned to trivia node. [#2490](https://github.com/fsprojects/fantomas/issues/2490)

## [5.2.0-alpha-009] - 2022-12-29

### Fixed

- ifdef removed when used on inline keyword in function. [#2017](https://github.com/fsprojects/fantomas/issues/2017)

### Changed

- Update FCS to 'Include inline in trivia', commit e30d14cb46f290050ac8e2bbea5e9b804b97bdde

## [5.2.0-alpha-008] - 2022-12-28

### Fixed

- else followed by //comment and then if has incorrect indention. [#2449](https://github.com/fsprojects/fantomas/issues/2449)
- Multiple List concat operators are not seen as the same operator. [#2472](https://github.com/fsprojects/fantomas/issues/2472)
- Multiline string inside lambda expression fails to format. [#1299](https://github.com/fsprojects/fantomas/issues/1299)
- Can't format fragment of source code with #if element, and keyword, and triple-slash comment. [#2360](https://github.com/fsprojects/fantomas/issues/2360)
- Wrong formatting applied to fragment of code with #if clause. [#2361](https://github.com/fsprojects/fantomas/issues/2361)
- Comment in middle of pattern fail formatting. [#1939](https://github.com/fsprojects/fantomas/issues/1939)

## [5.2.0-alpha-007] - 2022-12-26

### Fixed

- Comment dropped in constructor parameter list. [#1872](https://github.com/fsprojects/fantomas/issues/1872)
- Block comment before unit is missing. [#2660](https://github.com/fsprojects/fantomas/issues/2660)

### Changed

- Update config to accept a single option for multiline_bracket_style. [#2425](https://github.com/fsprojects/fantomas/issues/2425)

## [5.2.0-alpha-006] - 2022-12-22

### Fixed

- Conditional directives around internal keyword. [#628](https://github.com/fsprojects/fantomas/issues/628)

## [5.2.0-alpha-005] - 2022-12-16

### Fixed

- MultiLineLambdaClosingNewline didn't trigger correctly on line which was one character too long. [#2642](https://github.com/fsprojects/fantomas/issues/2642)

### Changed

- Enable ServerGarbageCollection. [#2655](https://github.com/fsprojects/fantomas/pull/2655)

## [5.2.0-alpha-004] - 2022-12-07

### Fixed

- genNode for patterns case by case. [#2644](https://github.com/fsprojects/fantomas/pull/2644)
- Mutable and private keywords are swapped. [#2646](https://github.com/fsprojects/fantomas/issues/2646)
- Stroustrup results in heavily indented second argument. [#2648](https://github.com/fsprojects/fantomas/issues/2648)
- Comment on first chained function call gets lost. [#2649](https://github.com/fsprojects/fantomas/issues/2649)
- Double indents in piped function call. [#2650](https://github.com/fsprojects/fantomas/issues/2650)

## [5.2.0-alpha-003] - 2022-12-05

### Fixed

- Attribute on ExplicitCtor is lost. [#2638](https://github.com/fsprojects/fantomas/issues/2638)
- Comment above single parameter in brackets breaks code due to wrong indentation. [#2594](https://github.com/fsprojects/fantomas/issues/2594)

## [5.2.0-alpha-002] - 2022-12-04

### Fixed

- Regression around `let ...  in` in multiline infix application. [#2633](https://github.com/fsprojects/fantomas/pull/2633)
- Improve TypeDefn. [#2636](https://github.com/fsprojects/fantomas/pull/2636)
- Trivia before equals in multiline implicit type constructor. [#2637](https://github.com/fsprojects/fantomas/pull/2637)

## [5.2.0-alpha-001] - 2022-11-30

### Changed

- Introduce custom internal syntax tree. [#2626](https://github.com/fsprojects/fantomas/pull/2626)

## [5.1.5] - 2022-12-22

### Fixed

- Call ignoreFile.IsIgnored with absolute path. [#2656](https://github.com/fsprojects/fantomas/pull/2656)

## [5.1.4] - 2022-11-30

### Fixed

- Indenting problem with `match` workaround for single-line stroustrup expressions [#2586](https://github.com/fsprojects/fantomas/issues/2586)

## [5.1.3] - 2022-11-14

### Fixed

- Idempotency problem with anonymous types in discriminated unions. [#2621](https://github.com/fsprojects/fantomas/issues/2621)

## [5.1.2] - 2022-11-09

### Changed

- Update to newer Fantomas.Client. [#2617](https://github.com/fsprojects/fantomas/issues/2617)

## [5.1.1] - 2022-11-07

### Fixed

- Comment is removed when using array index access syntax, without a leading dot. [#2611](https://github.com/fsprojects/fantomas/issues/2611)
- Interface in object expression is not printed. [#2604](https://github.com/fsprojects/fantomas/issues/2604)

## [5.1.0] - 2022-11-04

### Changed

- Official release.

## [5.1.0-beta-002] - 2022-10-29

### Fixed

- Idempotency problem with `struct end`. [#2592](https://github.com/fsprojects/fantomas/issues/2592)
- Idempotency problem when having a comment in an anonymous record and Stroustrup formatting. [#2566](https://github.com/fsprojects/fantomas/issues/2566)
- AlternativeLongMemberDefinitions breaks spacing around `type Blah as this`. [#2598](https://github.com/fsprojects/fantomas/issues/2598)
- Outdenting problem when specifying record with accessibility modifier. [#2597](https://github.com/fsprojects/fantomas/issues/2597)

## [5.1.0-beta-001] - 2022-10-19

### Fixed

- Comments get removed for method parameter with attribute. [#2585](https://github.com/fsprojects/fantomas/issues/2585)

### Changed

- Update FCS to 'TypeDefn and NamespaceOrModule leading trivia', commit 7d115d56cde12006dd26a3c5babd702df451b8e8

## [5.1.0-alpha-007] - 2022-10-14

### Changed

- Revert multiline alternative for prefix types. [#2582](https://github.com/fsprojects/fantomas/pull/2582)

## [5.1.0-alpha-006] - 2022-10-14

### Changed

- Formatting of anonymous record types respects fsharp_multiline_block_brackets_on_same_column. [#1167](https://github.com/fsprojects/fantomas/issues/1167)
- Update FCS to 'Leading keyword synbinding', commit 05201993cfaac663c72b6431d81f543e3d001dfe

## [5.1.0-alpha-005] - 2022-10-07

### Changed

- Control space in pattern by `fsharp_space_before_lowercase_invocation` and `fsharp_space_before_uppercase_invocation`. [fslang-design/issues/712](https://github.com/fsharp/fslang-design/issues/712)
- Style of base constructor calls. [fsharp/fslang-design#693](https://github.com/fsharp/fslang-design/issues/693)
- Style of multiline type annotations/ [fsharp/fslang-design#708](https://github.com/fsharp/fslang-design/issues/708)

### Fixed

- Comments in SynArgPats.NamePatPairs are lost. [#2541](https://github.com/fsprojects/fantomas/issues/2541)
- Vanity alignment used inside base ctor call. [#2111](https://github.com/fsprojects/fantomas/issues/2111)
- Add line break before start of argument list. [#2335](https://github.com/fsprojects/fantomas/issues/2335)

## [5.1.0-alpha-004] - 2022-10-07

### Changed

- Update FCS to 'Add extern keyword to SynBindingTrivia', commit 23d93522a56e139e2fc85e6d2591d38698ae8d38

### Fixed

- extern expression should respect page width. [#735](https://github.com/fsprojects/fantomas/issues/735)
- extern declaration inside type declaration is converted to let binding. [#1214](https://github.com/fsprojects/fantomas/issues/1214)
- extern with void return type is converted to let binding. [#1215](https://github.com/fsprojects/fantomas/issues/1215)
- extern C-like parameters are not supported. [#1216](https://github.com/fsprojects/fantomas/issues/1216)

## [5.1.0-alpha-003] - 2022-10-02

### Changed

- Function call with parenthesis around function name. [#2382](https://github.com/fsprojects/fantomas/issues/2382)
- Spaces added inside new index syntax. [#2494](https://github.com/fsprojects/fantomas/issues/2494)

## [5.1.0-alpha-002] - 2022-09-29

### Changed

- Update FCS to 'Parallel type checking for impl files with backing sig files', commit 51635bbebf36e39a86d06d96730e13cfc40a095f

## [5.1.0-alpha-001] - 2022-09-18

### Changed

- Update FCS to 'Introduce SynType.SignatureParameter', commit 8f59d364a0abccb04d4ec2f1cd09665dee298777

## [5.0.6] - 2022-10-13

### Fixed

- Overly aggressive de-indentation. [#2110](https://github.com/fsprojects/fantomas/issues/2110)
- Broken comma in match expression in parameter invocation. [#1869](https://github.com/fsprojects/fantomas/issues/1869)

## [5.0.5] - 2022-10-07

### Fixed

- Function lambda with type annotation breaks code. [#2295](https://github.com/fsprojects/fantomas/issues/2295)
- Incorrect scope chosen for trivia, hence comments lost. [#2535](https://github.com/fsprojects/fantomas/issues/2535)

## [5.0.4] - 2022-10-04

### Fixed

- Additional space before equals sign. [#2548](https://github.com/fsprojects/fantomas/issues/2548)
- Idempotency problem when DotSet / App / Paren. [#2549](https://github.com/fsprojects/fantomas/issues/2549)

## [5.0.3] - 2022-09-29

### Fixed

- Comments in anonymous record deleted after formatting. [#2538](https://github.com/fsprojects/fantomas/issues/2538)

## [5.0.2] - 2022-09-22

### Fixed

- Wrong generic constraint placement in ML-style generic definitions with multiple type parameters. [#1868](https://github.com/fsprojects/fantomas/issues/1868)
- Incorrect async indentation when inside of a match. [#2501](https://github.com/fsprojects/fantomas/issues/2501)
- Conditional directives before expression leads to invalid code with Stroustrup. [#2517](https://github.com/fsprojects/fantomas/issues/2517)

### Changed

- Building Fantomas in Visual Studio for dev errors. [#2447](https://github.com/fsprojects/fantomas/issues/2447)

## [5.0.1] - 2022-09-18

### Fixed

- Items.Item \<index> <- value gives wrong code. [#2498](https://github.com/fsprojects/fantomas/issues/2498)
- Incorrect Stroustrup indentation with let binding for anonymous record with expression. [#2508](https://github.com/fsprojects/fantomas/issues/2508)
- Equality comparison with a record with a with expression results in broken code. [#2507](https://github.com/fsprojects/fantomas/issues/2507)
- Stroustrup record type definition with access modifiers and members lead to invalid F# code [#2511](https://github.com/fsprojects/fantomas/issues/2511)

## [5.0.0] - 2022-09-16

### Fixed

- Open statement after module should get a newline before it. [#2502](https://github.com/fsprojects/fantomas/issues/2502)

## [5.0.0-beta-010] - 2022-09-10

### Fixed

- Record definition with accessibility modifier error using stroustrup style. [#2481](https://github.com/fsprojects/fantomas/issues/2481)
- Comments between tuple type are lost. [#2149](https://github.com/fsprojects/fantomas/issues/2149)
- Stack overflow on macOS with a big source-file. [#2485](https://github.com/fsprojects/fantomas/issues/2485)

## [5.0.0-beta-009] - 2022-09-02

### Fixed

- --check should fail if the number of newlines is different. [#2461](https://github.com/fsprojects/fantomas/issues/2461)
- Comment after closing brace of computation expression is lost. [#2466](https://github.com/fsprojects/fantomas/issues/2466)
- Match statements should not be split into separate lines between parentheses. [#2044](https://github.com/fsprojects/fantomas/issues/2044)

## [5.0.0-beta-008] - 2022-08-30

### Fixed

- List of functions misaligned and breaks (Elmish). [#2158](https://github.com/fsprojects/fantomas/issues/2158)
- Idempotency problem when Elmish Html. [#2195](https://github.com/fsprojects/fantomas/issues/2195)
- Splitting list results in code that doesn't compile. [#2201](https://github.com/fsprojects/fantomas/issues/2201)
- Idempotency problem when using a list with interpolated strings. [#2242](https://github.com/fsprojects/fantomas/issues/2242)
- Idempotency problem when using set and spread syntax. [#2392](https://github.com/fsprojects/fantomas/issues/2392)
- Formatting (-) returns ( - ). [#2452](https://github.com/fsprojects/fantomas/issues/2452)
- Comment after last case of function with operator is removed. [#2454](https://github.com/fsprojects/fantomas/issues/2454)
- Trailing whitespace in block comments should be preserved. [#2450](https://github.com/fsprojects/fantomas/issues/2450)

## [5.0.0-beta-007] - 2022-08-19

### Fixed

- `abstract` with docstring and comment gets split up. [#2433](https://github.com/fsprojects/fantomas/issues/2433)
- Invalid removal of space in operator which starts with `-`. [#2434](https://github.com/fsprojects/fantomas/issues/2434)
- Incorrect concatenation of lines with functions. [#2435](https://github.com/fsprojects/fantomas/issues/2435)

## [5.0.0-beta-006] - 2022-08-12

### Fixed

- Wrong comma placement results in "Possible incorrect indentation". [#2159](https://github.com/fsprojects/fantomas/issues/2159)
- Indentation warning for update record in infix operation. [#2355](https://github.com/fsprojects/fantomas/issues/2355)
- Use of A | B as c fails to format correctly. [#2289](https://github.com/fsprojects/fantomas/issues/2289)

### Changed

- Update FCS to 'Include star in topTupleType rule', commit f8b56cb6db3c90348810263fd7a5d37dc5719e92

## [5.0.0-beta-005] - 2022-08-03

### Changed

- Update FCS to 'SynType with single slash and type', commit e1f735546a907b0a511b818f10829b1d75139021

### Fixed

- Fantomas moves comma and breaks code. [#2381](https://github.com/fsprojects/fantomas/issues/2381)
- Idempotency problem for unit of measure. [2264](https://github.com/fsprojects/fantomas/issues/2264)
- Indent interface member after anonymous record as generic type. [#2396](https://github.com/fsprojects/fantomas/issues/2396)
- Unexpected concatenation of docstring lines after private modifier on DU. [#2401](https://github.com/fsprojects/fantomas/issues/2401)
- Star in tuple return type lost. [#2403](https://github.com/fsprojects/fantomas/issues/2403)

## [5.0.0-beta-004] - 2022-07-27

### Fixed

- Shebang directives get removed from scripts [#2367](https://github.com/fsprojects/fantomas/issues/2367)

## [5.0.0-beta-003] - 2022-07-26

### Changed

- Show a better error message when the folder does not exist. [#2341](https://github.com/fsprojects/fantomas/issues/2341)
- Update FCS to 'Use SynLongIdent in SynOpenDeclTarget.ModuleOrNamespace', commit c18989124a92cc26a736d89137254f1ca84d4880

### Fixed

- global keyword is escaped with single-backticks when used as part of a namespace/module open. [#2274](https://github.com/fsprojects/fantomas/issues/2274)
- global namespace should not be escaped. [#2366](https://github.com/fsprojects/fantomas/issues/2366)
- Trivia between xml doc and type not restored. [#2143](https://github.com/fsprojects/fantomas/issues/2143)

## [5.0.0-beta-002] - 2022-07-19

### Fixed

- Idempotency problem when using object expression and having a space between get / set lines. [#2372](https://github.com/fsprojects/fantomas/issues/2372)
- FSharp.Core version conflict between Fantomas.Core and Fantomas.FCS. [#2374](https://github.com/fsprojects/fantomas/issues/2374)

## [5.0.0-beta-001] - 2022-07-15

### Changed

- Don't mark optional parameters as required in public API. [#2350](https://github.com/fsprojects/fantomas/pull/2350)
- Update default value for v5. [#2288](https://github.com/fsprojects/fantomas/issues/2288)

### Fixed

- Content of #if block removed - Breaking Code on reformat. [#801](https://github.com/fsprojects/fantomas/issues/801)
- Using a compiler directive copies the previous(?) line in fsi files. [#1186](https://github.com/fsprojects/fantomas/issues/1186)
- Multiline if expression with multiline infix operations. [#1775](https://github.com/fsprojects/fantomas/issues/1775)

## [5.0.0-alpha-011] - 2022-07-08

### Changed

- Restore the CodeFormatter.MakeRange public API. [#2306](https://github.com/fsprojects/fantomas/pull/2306)
- Update FCS to 'Add arrow to SynType.Fun trivia.', commit 5a5a5f6cd07aa4a8326baa07d4f7af1305ced6f4
- Update FCS to 'Fix setter first', commit 267d0a57f217df756d9ac33c6aa4ffbfe3b53097
- Update style of long if/match expressions (See [fslang-design#646](https://github.com/fsharp/fslang-design/issues/646)). [#2334](https://github.com/fsprojects/fantomas/pull/2334)
- `--force` will now write a file even when the result is invalid. [#2346](https://github.com/fsprojects/fantomas/issues/2346)

### Added

- Add setting `fsharp_max_if_then_short_width`. [#2299](https://github.com/fsprojects/fantomas/issues/2299)

### Fixed

- KeepIndentInBranch not respected inside a let and match. [1825](https://github.com/fsprojects/fantomas/issues/1825)

### Removed

- `--stdin`, `--stdout` and `--fsi` flags. [#2346](https://github.com/fsprojects/fantomas/issues/2346)

## [5.0.0-alpha-010] - 2022-06-27

### Changed

- Restore the FormatSelection public API. [#2237](https://github.com/fsprojects/fantomas/issues/2237)
- Refactor list of TriviaNodeAssigner to tree structure. [#2271](https://github.com/fsprojects/fantomas/issues/2271)

## [5.0.0-alpha-009] - 2022-06-21

### Fixed

- Explicit interface with SpaceBeforeClassConstructor. [#2226](https://github.com/fsprojects/fantomas/issues/2226)
- Spaces around binary operators in units of measure. [#2207](https://github.com/fsprojects/fantomas/issues/2207)
- Trivia not restored after long identifier in SynField. [#2290](https://github.com/fsprojects/fantomas/pull/2290)
- Content after hash directive is lost. [#2293](https://github.com/fsprojects/fantomas/pull/2293)
- Idempotency problem with computation expression with generic parameter. [#2285](https://github.com/fsprojects/fantomas/pull/2285)

## [5.0.0-alpha-008] - 2022-05-28

### Fixed

- Superfluous space between negate and RationalConst. [#2265](https://github.com/fsprojects/fantomas/issues/2265)
- Idempotency problem with ParsedHashDirective in signature file. [#2258](https://github.com/fsprojects/fantomas/issues/2258)
- Keyword 'override' gets changed to 'member'. [#2221](https://github.com/fsprojects/fantomas/issues/2221)

### Changed

- Formatting of multi-constrained SRTP functions needs improvement. [#2230](https://github.com/fsprojects/fantomas/issues/2230)
- Try/With with a single clause. [#1881](https://github.com/fsprojects/fantomas/issues/1881)
- Long type argument with constraints is not respecting max_line_length. [#2266](https://github.com/fsprojects/fantomas/issues/2266)
- Long function argument with constraints is not respecting max_line_length. [#2267](https://github.com/fsprojects/fantomas/issues/2267)

### Removed

- Remove Fantomas.Extras. [#2269](https://github.com/fsprojects/fantomas/issues/2269)

## [5.0.0-alpha-007] - 2022-05-16

### Changed

- Update FCS to 'Add SynExpr.Dynamic to SyntaxTree.', commit b822e2793bd6387c40cfd5b25d604e002a253257
- Restore the validation API. [#2236](https://github.com/fsprojects/fantomas/issues/2236)
- Renamed `fsharp_experimental_stroupstrup_style` to `fsharp_experimental_stroustrup_style`. [#2257](https://github.com/fsprojects/fantomas/pull/2257)

## [5.0.0-alpha-006] - 2022-05-13

### Added

- Format function application that end with a list in the Stroustrup bracket style. [#2244](https://github.com/fsprojects/fantomas/pull/2244)
- Option to reduce multiple blank lines from source code. [#2198](https://github.com/fsprojects/fantomas/issues/2198)

### Removed

- Remove Elmish settings: `fsharp_max_elmish_width`, `fsharp_single_argument_web_mode` & `fsharp_disable_elmish_syntax`. [#2180](https://github.com/fsprojects/fantomas/issues/2180)
- Remove `fsharp_semicolon_at_end_of_line`. [#2247](https://github.com/fsprojects/fantomas/issues/2247)
- Remove `fsharp_keep_if_then_in_same_line`. [#2248](https://github.com/fsprojects/fantomas/issues/2248)
- Remove `fsharp_indent_on_try_with`. [#2249](https://github.com/fsprojects/fantomas/issues/2249)

### Changed

- Update FCS to 'More cleanup', commit e063dd2a7005faf953619ab4f232d1e3606c7ed2
- Rename `fsharp_ragnarok` to `fsharp_experimental_stroupstrup_style` and `fsharp_keep_indent_in_branch` to `fsharp_experimental_keep_indent_in_branch`. [#2251](https://github.com/fsprojects/fantomas/pull/2251)
- Consider wider default format for record declarations if any XML doc comments are present on fields. [#1879](https://github.com/fsprojects/fantomas/issues/1879)

### Fixed

- A space was added before paren lambda argument. [#2041](https://github.com/fsprojects/fantomas/issues/2041)
- Linq method call breaks because of space before paren lambda was added. [#2231](https://github.com/fsprojects/fantomas/issues/2231)

## [5.0.0-alpha-005] - 2022-05-07

### Fixed

- Fantomas v4.6.4 and onwards removes backticks. [#2164](https://github.com/fsprojects/fantomas/issues/2164)
- include is reserved keyword. [#2167](https://github.com/fsprojects/fantomas/issues/2167)
- base keyword given backticks when overriding with argument. [#2212](https://github.com/fsprojects/fantomas/issues/2212)
- Fantomas removes backticks around constraint. [#2116](https://github.com/fsprojects/fantomas/issues/2116)
- Keep backticks in identifiers. [#2034](https://github.com/fsprojects/fantomas/issues/2034)
- Parens stripped from custom definitions of op_Range and op_RangeStep operators. [#1842](https://github.com/fsprojects/fantomas/issues/1842)
- XML docs for commented code automatically removed. [#2186](https://github.com/fsprojects/fantomas/issues/2186)

## [5.0.0-alpha-004] - 2022-05-07

### Changed

- FCS: Expose FSharpParserDiagnostic from parseFile. [https://github.com/fsprojects/fantomas/pull/2233](https://github.com/fsprojects/fantomas/pull/2233)

## [5.0.0-alpha-003] - 2022-05-06

### Changed

- Don't add space between type of array and square brackets. [#2192](https://github.com/fsprojects/fantomas/issues/2192)
- Adjusted formatting of quotation expressions to latest F# style guide. [#661](https://github.com/fsharp/fslang-design/issues/661)
- Use F# compiler from the source files. [#2217](https://github.com/fsprojects/fantomas/issues/2217)
- Rename Fantomas to Fantomas.Core and fantomas-tool to fantomas. [#2174](https://github.com/fsprojects/fantomas/issues/2174)
- Update logo. [#2229](https://github.com/fsprojects/fantomas/pull/2229)

### Fixed

- Idempotency problem with multiline quotation expressions. [#2203](https://github.com/fsprojects/fantomas/issues/2203)

## [5.0.0-alpha-002] - 2022-04-04

### Changed

- Target net6.0 for fantomas-tool.

## [5.0.0-alpha-001] - 2022-03-19

### Added

- Initial settings for strousrup bracket style. [#2161](https://github.com/fsprojects/fantomas/pull/2161)

## [4.7.9] - 2022-05-02

### Changed

- Add `fable_modules` to the directories which are always excluded. [Fable 3.4](https://github.com/fable-compiler/Fable/releases/tag/3.4.0)

### Fixed

- Let binding after match lambda is moved outside of nested module. [#2214](https://github.com/fsprojects/fantomas/issues/2214)

## [4.7.8] - 2022-04-25

### Fixed

- Breaks float range with step-size when trailing 0 is omitted. [#2171](https://github.com/fsprojects/fantomas/issues/2171)
- Fantomas inserts a space between array variable and indexer. [#2106](https://github.com/fsprojects/fantomas/issues/2106)

## [4.7.7] - 2022-04-20

### Fixed

- Multiline parentheses objectExpression in indexer expression. [#2176](https://github.com/fsprojects/fantomas/issues/2176)
- Blank line over SynEnumCase is restored incorrectly. [#2155](https://github.com/fsprojects/fantomas/issues/2155)
- XML Doc comments on DU cases seem to get shuffled. [#2188](https://github.com/fsprojects/fantomas/issues/2188)
- Comment after bar is lost in single case DU. [#2182](https://github.com/fsprojects/fantomas/issues/2182)
- Piped lambda with if-then-else can break code. [#2196](https://github.com/fsprojects/fantomas/issues/2196)

## [4.7.6] - 2022-04-04

### Fixed

- SRTP or condition disappear when non-generic type is used. [#2168](https://github.com/fsprojects/fantomas/issues/2168)
- Multiline AbstractSlot without constraints introduces newline [#2175](https://github.com/fsprojects/fantomas/issues/2175)

## [4.7.5] - 2022-03-27

### Fixed

- Only load the .fantomasignore file once, except for the daemon. [#2097](https://github.com/fsprojects/fantomas/pull/2097)

## [4.7.4] - 2022-03-25

### Fixed

- DotGet in quotation should be further indented. [#2154](https://github.com/fsprojects/fantomas/issues/2154)
- Reformatting multiple array index operators (v6 style) adds spaces that are invalid [#2151](https://github.com/fsprojects/fantomas/issues/2151)

## [4.7.3] - 2022-03-12

### Fixed

- Option parameter name is lost in tuple. [#2144](https://github.com/fsprojects/fantomas/issues/2144)
- Trivia between XmlDoc and member is not printed. [#2147](https://github.com/fsprojects/fantomas/issues/2147)
- Emit correct keyword for properties with both getter and setter specified [#2129](https://github.com/fsprojects/fantomas/issues/2129)
- Duplicate ///-comments when immediately preceded by a //-comment. [#2152](https://github.com/fsprojects/fantomas/issues/2152)

## [4.7.2] - 2022-03-11

### Fixed

- Reordering comments on modules. [#2141](https://github.com/fsprojects/fantomas/issues/2141)

## [4.7.1] - 2022-03-08

### Fixed

- Comment after equals is remove in anonymous record. [#1921](https://github.com/fsprojects/fantomas/issues/1921)
- Comment after equals in record type is lost. [#2001](https://github.com/fsprojects/fantomas/issues/2001)
- Comment after match keyword is lost. [#1851](https://github.com/fsprojects/fantomas/issues/1851)
- Preserve in keyword on next line. [#1182](https://github.com/fsprojects/fantomas/issues/1182)
- Remove Ionide.KeepAChangelog.Tasks and Dotnet.ReproducibleBuilds as NuGet dependencies. [#2131](https://github.com/fsprojects/fantomas/pull/2131)
- Comment lost between attribute and member. [#2130](https://github.com/fsprojects/fantomas/issues/2130)

## [4.7.0] - 2022-03-04

### Changed

- Always add a space for multiple curried args invocation. [#2087](https://github.com/fsprojects/fantomas/issues/2087)
- Update FCS to 41.0.3. [#2122](https://github.com/fsprojects/fantomas/pull/2122)
- Print XML Document comments from AST. [#1878](https://github.com/fsprojects/fantomas/issues/1878)

## [4.6.6] - 2022-03-04

### Changed

- Update .NET SDK to 6.0.200. [#2105](https://github.com/fsprojects/fantomas/pull/2105)
- Lock FCS version in Fantomas nuspec. [#2118](https://github.com/fsprojects/fantomas/issues/2118)

### Fixed

- Keep copyInfo for record fixed at starting column. [#2109](https://github.com/fsprojects/fantomas/issues/2109)
- Unexpected expression: Fixed. [#2112](https://github.com/fsprojects/fantomas/issues/2112)
- Fixed typo in Formatting-Elmish-code.md [#2120](https://github.com/fsprojects/fantomas/pull/2120)

## [4.6.5] - 2022-02-18

### Changed

- Use [KeepAChangelog](https://keepachangelog.com/en/1.0.0/#how) instead of `RELEASE_NOTES.md`. [#2095](https://github.com/fsprojects/fantomas/pull/2095)

### Fixed

- Error formatting defines #if (!DEBUG) ... #endif (no #else). [#2098](https://github.com/fsprojects/fantomas/issues/2098)
- Single block comment in namespace is disappearing. [#1951](https://github.com/fsprojects/fantomas/issues/1951)
- Unexpected newline added before let bang. [#1932](https://github.com/fsprojects/fantomas/issues/1932)
- Creating anonymous record based on a function call with a list arg fails. [#1749](https://github.com/fsprojects/fantomas/issues/1749)
- Access modifier is lost in extern declaration. [#1213](https://github.com/fsprojects/fantomas/issues/1213)
- Unexpected indentation in if-else when using keep_if_then_in_same_line=true. [#1160](https://github.com/fsprojects/fantomas/issues/1160)
- Add additional information about the style guide in CONTRIBUTING.md. [#2078](https://github.com/fsprojects/fantomas/pull/2078)
- Fix FSharp compiler docs link for SynExpr. [#2082](https://github.com/fsprojects/fantomas/pull/2082)
- Fix FSharp compiler docs link for SynExpr.DotGet expression. [#2084](https://github.com/fsprojects/fantomas/pull/2084)
- Pre push hook to ensure code is formatted on upload. [#2085](https://github.com/fsprojects/fantomas/pull/2085)
- Explain what's needed to close issues, that aren't reproducible anymore. [#2092](https://github.com/fsprojects/fantomas/pull/2092)

## [4.6.4] - 2022-02-11

### Fixed

- type declaration loses 'when' qualifier. [#2075](https://github.com/fsprojects/fantomas/issues/2075)
- Comments in anonymous record values are deleted. [#2067](https://github.com/fsprojects/fantomas/issues/2067)
- Comment after [] is lost, more common in records. [#2043](https://github.com/fsprojects/fantomas/issues/2043)
- Named argument should have a space. [#1877](https://github.com/fsprojects/fantomas/issues/1877)

## [4.6.3] - 2022-02-08

### Changed

- Running fake build locally. [#2056](https://github.com/fsprojects/fantomas/issues/2056)
- Replace Gitter with Discord. [#2070](https://github.com/fsprojects/fantomas/pull/2070)

### Fixed

- Spaces are lost in multi range expression. [#2071](https://github.com/fsprojects/fantomas/issues/2071)

## [4.6.2] - 2022-02-06

### Fixed

- Comment in method chain gets deleted. [#2062](https://github.com/fsprojects/fantomas/issues/2062)
- Idempotency and correctness problem when using multiple if statements as list comprehension. [#2055](https://github.com/fsprojects/fantomas/issues/2055)
- Comment inside LongIdentWithDots not preserved. [#2027](https://github.com/fsprojects/fantomas/issues/2027)
- Consecutive #load statements are merged into one line if namespace is declared below. [#2014](https://github.com/fsprojects/fantomas/issues/2014)
- Line of code including a backward composition operator causes error. [#1998](https://github.com/fsprojects/fantomas/issues/1998)

## [4.6.1] - 2022-02-01

### Fixed

- Type parameter comment lost in formatting. [#2052](https://github.com/fsprojects/fantomas/issues/2052)
- Unicode string containing "\000" is replaced by null character when being formatted. [#2050](https://github.com/fsprojects/fantomas/issues/2050)
- Idempotency problem when comment after opening bracket in Elmish expression without children. [#2037](https://github.com/fsprojects/fantomas/issues/2037)
- Default settings in .editorconfig files. [#2030](https://github.com/fsprojects/fantomas/issues/2030)
- "cannot determine if synExpr Paren" when Lambda after If expression. [#2015](https://github.com/fsprojects/fantomas/issues/2015)
- Comment removed in do binding. [#1875](https://github.com/fsprojects/fantomas/issues/1875)
- Comment after arrow is missing in SynExpr.Lambda. [#1870](https://github.com/fsprojects/fantomas/issues/1870)
- else if turned into elif when KeepIndentInBranch = true. [#1818](https://github.com/fsprojects/fantomas/issues/1818)
- Comment after closing brace in nested record is lost with default settings. [#1172](https://github.com/fsprojects/fantomas/issues/1172)
- Inconsistent spacing of multiline object expressions in lists with default settings. [#1170](https://github.com/fsprojects/fantomas/issues/1170)
- type definition in signature file wrapped with hash directives. [#1115](https://github.com/fsprojects/fantomas/issues/1115)
- Strict mode strips literal strings. [#560](https://github.com/fsprojects/fantomas/issues/560)

## [4.6.0] - 2022-01-14

### Changed

- Unify Fantomas versions across editors. [#1844](https://github.com/fsprojects/fantomas/issues/1844)
- Update formatting types in signatures (See [fslang-design](https://github.com/fsharp/fslang-design/issues/644)). [#1994](https://github.com/fsprojects/fantomas/pull/1994)
- Read editorconfig settings before overwriting settings with request configuration. [#2006](https://github.com/fsprojects/fantomas/pull/2006)
- Expose configuration documentation in Fantomas.Daemon [#1956](https://github.com/fsprojects/fantomas/pull/1956)
- Update FCS to 41.0.1 [#1949](https://github.com/fsprojects/fantomas/pull/1949)
- Wider default fsharp_max_value_binding_width. [#1947](https://github.com/fsprojects/fantomas/pull/1947)
- Update FCS to 41.0.0-preview.21472.3 [#1927](https://github.com/fsprojects/fantomas/pull/1927)
- Update record should indent from the curly brace instead of the identifier. [#1876](https://github.com/fsprojects/fantomas/issues/1876)
- Update style of lambda argument. [#1871](https://github.com/fsprojects/fantomas/issues/1871)
- Update to FCS 40.0.1-preview.21352.5

### Added

- Editor.config: insert_final_newline. [#2002](https://github.com/fsprojects/fantomas/issues/2002)

### Fixed

- Comment lost between attribute and nested module [#2016](https://github.com/fsprojects/fantomas/issues/2016)
- Incorrect new array indexing formatting. [#1985](https://github.com/fsprojects/fantomas/issues/1985)
- Idempotency problem when exception definition used in signature file. [#1974](https://github.com/fsprojects/fantomas/issues/1974)
- Create parsingOption via CodeFormatterImpl helper. [#1946](https://github.com/fsprojects/fantomas/pull/1946)
- Explicit call of active pattern fails. [#1937](https://github.com/fsprojects/fantomas/issues/1937)
- Idempotency problem when destructing a record inside a lambda argument. [#1922](https://github.com/fsprojects/fantomas/issues/1922)
- Exception with boolean constant in #if. [#2013](https://github.com/fsprojects/fantomas/issues/2013)

## [4.5.12] - 2022-01-08

### Fixed

- Strings containing spaces at end of line change meaning. [#1941](https://github.com/fsprojects/fantomas/issues/1941)
- Explicit class/end/with loses members. [#1940](https://github.com/fsprojects/fantomas/issues/1940)
- Idempotency problem when static member with get. [#1913](https://github.com/fsprojects/fantomas/issues/1913)

## [4.5.11] - 2021-12-29

### Fixed

- KeepIndentInBranch not being respected. [#2003](https://github.com/fsprojects/fantomas/issues/2003)

## [4.5.10] - 2021-12-04

### Fixed

- Fantomas writes even when not necessary. [#1984](https://github.com/fsprojects/fantomas/issues/1984)

## [4.5.9] - 2021-11-24

### Fixed

- Operator application to some literals doesn't preserve spacing. [#1979](https://github.com/fsprojects/fantomas/issues/1979)

## [4.5.8] - 2021-11-19

### Fixed

- Fantomas is unable to format valid F# (.net 6.0) program. [#1969](https://github.com/fsprojects/fantomas/issues/1969)
- Attributes on static members of recursive types formats incorrectly. [#1962](https://github.com/fsprojects/fantomas/issues/1962)
- val mutable in signature loses 'mutable'. [#1954](https://github.com/fsprojects/fantomas/issues/1954)
- Literals in signatures lose values. [#1953](https://github.com/fsprojects/fantomas/issues/1953)
- Attribute on member of mutually dependent types fails to validate. [#1918](https://github.com/fsprojects/fantomas/issues/1918)
- Wrong code is generated for member attribute in recursive type. [#1898](https://github.com/fsprojects/fantomas/issues/1898)
- Attribute on type function incorrectly placed for 'and' types. [#1874](https://github.com/fsprojects/fantomas/issues/1874)

## [4.5.7] - 2021-11-07

### Fixed

- Formatting power operator in code quotation pattern match fails. [#1945](https://github.com/fsprojects/fantomas/issues/1945)

## [4.5.6] - 2021-11-03

### Fixed

- Offside code created when base constructor wraps across lines. [#1942](https://github.com/fsprojects/fantomas/issues/1942)
- Extra space in val and member bindings in signature files. [#1934](https://github.com/fsprojects/fantomas/issues/1934)

## [4.5.5] - 2021-10-27

### Fixed

- Provide more information when string merge failed. [#1904](https://github.com/fsprojects/fantomas/issues/1904)
- Comment gets duplicated. [#1912](https://github.com/fsprojects/fantomas/issues/1912)
- Vanity alignment used when splitting line in match block. [#1901](https://github.com/fsprojects/fantomas/issues/1901)
- Unexpected loss of newline in closing bracket. [#1835](https://github.com/fsprojects/fantomas/issues/1835)
- Relative patterns in .fantomasignore don't match any files. [#1713](https://github.com/fsprojects/fantomas/issues/1713)

## [4.5.4] - 2021-10-05

### Fixed

- Documentation contains reference to infix multiline formatter even though it's removed. [#1884](https://github.com/fsprojects/fantomas/issues/1884)
- Newline was introduced in Sequential with LetBang. [#1882](https://github.com/fsprojects/fantomas/issues/1882)
- Vanity alignment used when calling base constructor. [#1442](https://github.com/fsprojects/fantomas/issues/1442)

## [4.5.3] - 2021-09-07

### Fixed

- indented #if directive inside another non-indented #if directive drops significant whitespace. [#1866](https://github.com/fsprojects/fantomas/issues/1866)

## [4.5.2] - 2021-08-11

### Fixed

- Dropped comment with function with type parameter. [#1861](https://github.com/fsprojects/fantomas/issues/1861)
- Comment dropped in a multi-option match. [#1855](https://github.com/fsprojects/fantomas/issues/1855)
- StackoverflowException when formatted long triple-quoted strings. [#1837](https://github.com/fsprojects/fantomas/issues/1837)
- Comment removed in match. [#1677](https://github.com/fsprojects/fantomas/issues/1677)

## [4.5.1] - 2021-07-24

### Fixed

- StackOverflow exceptions when collecting ColMultilineItem list. [#1839](https://github.com/fsprojects/fantomas/issues/1839)
- Overly indented members on a record type with accessibility modifier. [#1824](https://github.com/fsprojects/fantomas/issues/1824)
- MultiLineLambdaClosingNewline not respected with function keyword. [#1823](https://github.com/fsprojects/fantomas/issues/1823)
- Comment is lost at the end of a match. [#1822](https://github.com/fsprojects/fantomas/issues/1822)

### Changed

- Honor .fantomasignore file when processing a folder. [#1834](https://github.com/fsprojects/fantomas/pull/1834)

## [4.5.0] - 2021-07-07

### Added

- Always place bar in front of discriminated union. [#1750](https://github.com/fsprojects/fantomas/issues/1750)
- Support multiple files/dirs as command-line arguments. [#1696](https://github.com/fsprojects/fantomas/issues/1696)
- Disable empty line between mutually recursive type. [#1658](https://github.com/fsprojects/fantomas/issues/1658)
- BlankLinesAroundNestedMultilineExpressions. [#1587](https://github.com/fsprojects/fantomas/pull/1587)

### Changed

- Initial support of KeepIndentInBranch. [#1361](https://github.com/fsprojects/fantomas/issues/1361)
- Update to FCS 39 [#1479](https://github.com/fsprojects/fantomas/pull/1479)

### Fixed

- Collect empty define block as single trivia. [#1528](https://github.com/fsprojects/fantomas/pull/1528)
- Refactor ASTTransformer. [#1497](https://github.com/fsprojects/fantomas/pull/1497)
- replace genTypeByLookup with Trivia. [#594](https://github.com/fsprojects/fantomas/issues/594)
- Space between identifier and then is lost. [#1816](https://github.com/fsprojects/fantomas/issues/1816)
- KeepIndentInBranch causing offside error in if condition. [#1812](https://github.com/fsprojects/fantomas/issues/1812)
- Indentation warnings for multiline match expression. [#1774](https://github.com/fsprojects/fantomas/issues/1774)
- Extra indentation on match-case block. [#1234](https://github.com/fsprojects/fantomas/issues/1234)
- Fantomas introduces meaningless match block. [#1806](https://github.com/fsprojects/fantomas/issues/1806)
- Lazy causes indentation to produce invalid F#. [#1805](https://github.com/fsprojects/fantomas/issues/1805)
- Nested Fluent API produces wrong code: misses indentation. [#1804](https://github.com/fsprojects/fantomas/issues/1804)
- Tuple should be consider short branch in KeepIndentInBranch setting. [#1800](https://github.com/fsprojects/fantomas/issues/1800)
- Fantomas adds "of" to a union case when it is seemingly _too long_. [#1796](https://github.com/fsprojects/fantomas/issues/1796)
- Function application in if expression should remain on single line. [#1795](https://github.com/fsprojects/fantomas/issues/1795)
- Conditional code is not printed. [#1794](https://github.com/fsprojects/fantomas/issues/1794)
- Records in list in a pattern match always have a semicolon. [#1793](https://github.com/fsprojects/fantomas/issues/1793)
- parenthesis expression in then should further indent inner expression. [#1777](https://github.com/fsprojects/fantomas/issues/1777)
- Wild cards in lambda. [#1789](https://github.com/fsprojects/fantomas/issues/1789)
- Soundness regression in 4.5.0-beta-001. Nested lambdas are stripped. [#1782](https://github.com/fsprojects/fantomas/issues/1782)
- KeepIndentInBranch not respected when returning short function application. [#1779](https://github.com/fsprojects/fantomas/issues/1779)
- Hash directive not printed above recursive binding. [#1776](https://github.com/fsprojects/fantomas/issues/1776)
- Fantomas adds space before colon when SpaceBeforeColon is false. [#1773](https://github.com/fsprojects/fantomas/issues/1773)
- Long return expression not formatted multiline. [#1771](https://github.com/fsprojects/fantomas/issues/1771)
- Add support for LibraryOnlyStaticOptimization. [#1769](https://github.com/fsprojects/fantomas/issues/1769)
- fsharp_keep_indent_in_branch not respected for multiline infix expression. [#1768](https://github.com/fsprojects/fantomas/issues/1768)
- Inline lambda in argument list causes problems for argument chopping and lambda alignment. [#1028](https://github.com/fsprojects/fantomas/issues/1028)
- Difference in behavior between signature and implementation files for single case DU. [#973](https://github.com/fsprojects/fantomas/issues/973)
- Concatenation of multi-line """ strings mis-indented. [#639](https://github.com/fsprojects/fantomas/issues/639)
- Comment after arrow lost with KeepIndentInBranch. [#1759](https://github.com/fsprojects/fantomas/issues/1759)
- Multiline if/then/else in infix expression. [#1757](https://github.com/fsprojects/fantomas/issues/1757)
- Newline and comment trivia are mixed up. [#1468](https://github.com/fsprojects/fantomas/issues/1468)
- Inline lambda in argument list causes problems for argument chopping and lambda alignment. [#1028](https://github.com/fsprojects/fantomas/issues/1028)
- Difference in behavior between signature and implementation files for single case DU. [#973](https://github.com/fsprojects/fantomas/issues/973)
- Concatenation of multi-line """ strings mis-indented. [#639](https://github.com/fsprojects/fantomas/issues/639)
- Trivia before SynPat.Paren. [#1753](https://github.com/fsprojects/fantomas/issues/1753)
- Idempotency problem when trailing comment is present. [#1538](https://github.com/fsprojects/fantomas/issues/1538)
- Offside error after formatting with MultiLineLambdaClosingNewline. [#1741](https://github.com/fsprojects/fantomas/issues/1741)
- Pipe character missing in single-case try/with. [#1571](https://github.com/fsprojects/fantomas/issues/1571)
- Multiline if condition in KeepIndentInBranch leads to warnings. [#1729](https://github.com/fsprojects/fantomas/issues/1729)
- KeepIndentInBranch not respected for values. [#1728](https://github.com/fsprojects/fantomas/issues/1728)
- KeepIndentInBranch not respected. [#1717](https://github.com/fsprojects/fantomas/issues/1717)
- Bad interaction between KeepIndentInBranch and MultiLambdaClosingNewLine. [#1715](https://github.com/fsprojects/fantomas/issues/1715)
- KeepIndentInBranch not being respected. [#1714](https://github.com/fsprojects/fantomas/issues/1714)
- Breaking method chain in the middle of an if statement causes offside error. [#1712](https://github.com/fsprojects/fantomas/issues/1712)
- Offside error when a comment appears before a match statement in pipeline. [#1711](https://github.com/fsprojects/fantomas/issues/1711)
- Line comment after short pattern match clause causes additional parenthesis. [#1721](https://github.com/fsprojects/fantomas/issues/1721)
- Appending two lists with @ fails. [#1719](https://github.com/fsprojects/fantomas/issues/1719)
- Leading block comment makes type multiline. [#1718](https://github.com/fsprojects/fantomas/issues/1718)
- List concat chain using operators fails to format. [#1188](https://github.com/fsprojects/fantomas/issues/1188)
- Unexpected newline after inner let binding. [#1709](https://github.com/fsprojects/fantomas/issues/1709)
- Currying a pair gets spread over multiple lines. [#1700](https://github.com/fsprojects/fantomas/issues/1700)
- Additional parentheses are introduced when match is piped. [#1698](https://github.com/fsprojects/fantomas/issues/1698)
- \t in string replaced by ASCII 9. [#1695](https://github.com/fsprojects/fantomas/issues/1695)
- Idempotency problem with nested else if. [#1648](https://github.com/fsprojects/fantomas/issues/1648)
- Idempotency problem with ifdef in a function. [#1646](https://github.com/fsprojects/fantomas/issues/1646)
- string interpolation part crossing max line length introduces new line and lots of whitespace. [#1511](https://github.com/fsprojects/fantomas/issues/1511)
- Splitting generic type parameters over multiple lines sometimes puts the break in an invalid place. [#1687](https://github.com/fsprojects/fantomas/issues/1687)
- Idempotency problem related to comments in with. [#1686](https://github.com/fsprojects/fantomas/issues/1686)
- Upcast requires a line break but is not given one. [#1685](https://github.com/fsprojects/fantomas/issues/1685)
- Idempotency problem when trying to format a type with method chaining in it. [#1681](https://github.com/fsprojects/fantomas/issues/1681)
- Line comments after null value used as argument in function call are removed. [#1676](https://github.com/fsprojects/fantomas/issues/1676)
- Idempotency problem when trying to format a type with method chaining in it. [#1681](https://github.com/fsprojects/fantomas/issues/1681)
- Comment after constant got moved to the next line. [#1671](https://github.com/fsprojects/fantomas/issues/1671)
- Idempotency problem when ending with a comment. [#1649](https://github.com/fsprojects/fantomas/issues/1649)
- end_of_line not respecting when file has ifdef. [#1673](https://github.com/fsprojects/fantomas/issues/1673)
- Attributes in a recursive type get misplaced. [#1668](https://github.com/fsprojects/fantomas/issues/1668)
- alternative_long_member_definitions docs. [#1666](https://github.com/fsprojects/fantomas/issues/1666)
- Stack overflow on macOS for long pipelines. [#1453](https://github.com/fsprojects/fantomas/issues/1453)
- Comment inside empty Elmish children is lost. [#1179](https://github.com/fsprojects/fantomas/issues/1179)
- Long .Setup line in Moq code results in broken indentation. [#1662](https://github.com/fsprojects/fantomas/issues/1662)
- Don't introduce parenthesis around SynPat.IsInst. [#1660](https://github.com/fsprojects/fantomas/issues/1660)
- Offside error splitting long line. [#1651](https://github.com/fsprojects/fantomas/issues/1651)
- Offside errors after formatting. [#1650](https://github.com/fsprojects/fantomas/issues/1650)
- Idempotency problem with with block. [#1647](https://github.com/fsprojects/fantomas/issues/1647)
- Formatting code makes Interpolated verbatim strings to non-verbatim strings, which breaks the code. [#1645](https://github.com/fsprojects/fantomas/issues/1645)
- Comment stripped in a record with semi-colons. [#1643](https://github.com/fsprojects/fantomas/issues/1643)
- Another shape which isn't respecting KeepIndentInBranch. [#1638](https://github.com/fsprojects/fantomas/issues/1638)
- Incorrect code when function type parameter would break over line. [#1637](https://github.com/fsprojects/fantomas/issues/1637)
- Multiline type parameter arguments inside indentation. [#1611](https://github.com/fsprojects/fantomas/issues/1611)
- Fantomas add extra parenthesis in desugared lambda. [#1631](https://github.com/fsprojects/fantomas/issues/1631)
- Mutually recursive functions break with function invocation above definition. [#1628](https://github.com/fsprojects/fantomas/issues/1628)
- Removal of bar in one-case DU. [#1563](https://github.com/fsprojects/fantomas/issues/1563)
- Multiline type signature is not unindent. [#1624](https://github.com/fsprojects/fantomas/issues/1624)
- Failure to unindent with KeepIndentInBranch. [#1621](https://github.com/fsprojects/fantomas/issues/1621)
- Some of newlines in string interpolation is deleted. [#1613](https://github.com/fsprojects/fantomas/issues/1613)
- Idempotency problem when piping just before the keyword in. [#1610](https://github.com/fsprojects/fantomas/issues/1610)
- Idempotency problem with lazy. [#1609](https://github.com/fsprojects/fantomas/issues/1609)
- Idempotency issue with let … in. [#1608](https://github.com/fsprojects/fantomas/issues/1608)
- Idempotency problem when splitting && over multiple lines. [#1607](https://github.com/fsprojects/fantomas/issues/1607)
- Idempotency problem when splitting if-clause over multiple lines. [#1606](https://github.com/fsprojects/fantomas/issues/1606)
- Idempotency problem with recursive types in FSI. [#1605](https://github.com/fsprojects/fantomas/issues/1605)
- Idempotency problem with comments at the end of code. [#1604](https://github.com/fsprojects/fantomas/issues/1604)
- Block comment in Elmish expression removed. [#1601](https://github.com/fsprojects/fantomas/issues/1601)
- System.Exception: was not expecting token DOLLAR. [#1598](https://github.com/fsprojects/fantomas/issues/1598)
- Define before opening bracket. [#1597](https://github.com/fsprojects/fantomas/issues/1597)
- Swap internal and inline in signature file. [#1590](https://github.com/fsprojects/fantomas/issues/1590)
- member laced with conditional. [#1589](https://github.com/fsprojects/fantomas/issues/1589)
- if expression is not indented. [#1588](https://github.com/fsprojects/fantomas/issues/1588)
- Fantomas throws an exception with custom operator (>??). [#1533](https://github.com/fsprojects/fantomas/issues/1533)
- Unexpected identifier in lambda expression when using pre processor directives. [#1484](https://github.com/fsprojects/fantomas/issues/1484)
- FormatException: Unexpected symbol '|' for DU case under pre-processor directive. [#1483](https://github.com/fsprojects/fantomas/issues/1483)
- End-of-line comments lost when formatting multiline type function signature. [#1287](https://github.com/fsprojects/fantomas/issues/1287)
- Comments are sometimes removed unexpectedly during formatting. [#1276](https://github.com/fsprojects/fantomas/issues/1276)
- max_line_length not respected in mutliline infix expression in if. [#1584](https://github.com/fsprojects/fantomas/issues/1584)
- Const() stripped from string literals break. [#1574](https://github.com/fsprojects/fantomas/issues/1574)
- Conversion of & to byref is invalid in extern function declaration. [#1567](https://github.com/fsprojects/fantomas/issues/1567)
- Quote character in a comment results in removing code inside preprocessor directive. [#1504](https://github.com/fsprojects/fantomas/issues/1504)
- Documentation comment for primary class constructor is removed. [#1286](https://github.com/fsprojects/fantomas/issues/1286)
- A comment before an anonymous function gets swallowed up. [#1190](https://github.com/fsprojects/fantomas/issues/1190)
- KeepIndentInBranch not being respected?. [#1569](https://github.com/fsprojects/fantomas/issues/1569)
- Split of very long function call in if body. [#1564](https://github.com/fsprojects/fantomas/issues/1564)
- fsi extension loses docstring in mutually recursive type. [#1562](https://github.com/fsprojects/fantomas/issues/1562)
- .fsi extension: attribute followed by docstring loses the docstring. [#1561](https://github.com/fsprojects/fantomas/issues/1561)
- .fsi extension causes first DU case's docstring to be lost. [#1560](https://github.com/fsprojects/fantomas/issues/1560)
- KeepIfThenInSameLine breaks function indentation. [#1559](https://github.com/fsprojects/fantomas/issues/1559)
- All SynExpr should start on next line and indent. [#1556](https://github.com/fsprojects/fantomas/issues/1556)
- Missing indentation when using pattern matching via anonymous functions in a pipeline. [#614](https://github.com/fsprojects/fantomas/issues/614)
- Required type arguments are removed with DotGet lambda. [#1550](https://github.com/fsprojects/fantomas/issues/1550)
- Fantomas removes the format string from string interpolation. [#1549](https://github.com/fsprojects/fantomas/issues/1549)
- Missing in keyword. [#1548](https://github.com/fsprojects/fantomas/issues/1548)
- Pattern inside when clause. [#1545](https://github.com/fsprojects/fantomas/issues/1545)
- Hash defines in let binding. [#1543](https://github.com/fsprojects/fantomas/issues/1543)
- Comments are stripped at the end of a vertical list. [#1541](https://github.com/fsprojects/fantomas/issues/1541)
- Idempotency problem when match is follow by pipe. [#1532](https://github.com/fsprojects/fantomas/issues/1532)
- Idempotency problem when exceptions in signature file. [#1531](https://github.com/fsprojects/fantomas/issues/1531)
- Exception - detect of multiple defines when define surrounds a DU member. [#1503](https://github.com/fsprojects/fantomas/issues/1503)
- DotGet infix expression. [#1529](https://github.com/fsprojects/fantomas/issues/1529)
- SynPat.Or should have the same indent. [#1522](https://github.com/fsprojects/fantomas/issues/1522)
- DotGet with parenthesis. [#1521](https://github.com/fsprojects/fantomas/issues/1521)
- Trivia regressions around SynConst. [#1518](https://github.com/fsprojects/fantomas/issues/1518)
- Long signatures have additonal newline inserted and don't respect the indent from the config. [#1515](https://github.com/fsprojects/fantomas/issues/1515)
- Bad formatting when using elmish style + empty arrays. [#1510](https://github.com/fsprojects/fantomas/issues/1510)
- \xHH escapes in string literal are expanded. [#1508](https://github.com/fsprojects/fantomas/issues/1508)
- Indentation of pattern match clause. [#1501](https://github.com/fsprojects/fantomas/issues/1501)
- Class parameters expands unit for long lines. [#1494](https://github.com/fsprojects/fantomas/issues/1494)
- Comments inside Elmish gets repeated. [#1347](https://github.com/fsprojects/fantomas/issues/1347)
- Extra space throws exception. [#1476](https://github.com/fsprojects/fantomas/issues/1476)
- comment deleted on reformat. [#1343](https://github.com/fsprojects/fantomas/issues/1343)

## [4.4.0] - 2021-02-25

### Changed

- Revisit SynExpr.IfThenElse. [#1258](https://github.com/fsprojects/fantomas/issues/1258)
- Target netcoreapp3.1 for fantomas-tool.
- Stricter trivia selection. [#1304](https://github.com/fsprojects/fantomas/pull/1304)

### Fixed

- Idempotency problem when function argument's type annotation requires brackets. [#1470](https://github.com/fsprojects/fantomas/issues/1470)
- Inconsistency about when fantomas decides to split `()` (unit) to the next line. [#1469](https://github.com/fsprojects/fantomas/issues/1469)
- Unexpected newline between hash directives. [#1464](https://github.com/fsprojects/fantomas/issues/1464)
- Oscillating newlines in custom computation expression. [#1463](https://github.com/fsprojects/fantomas/issues/1463)
- Violation of "avoid name-sensitive alignments" clause. [#1422](https://github.com/fsprojects/fantomas/issues/1422)
- Incorrectly combines tokens when formatting. [#1407](https://github.com/fsprojects/fantomas/issues/1407)
- string interpolation with multi-line string causes literal part to change. [#1451](https://github.com/fsprojects/fantomas/issues/1451)
- `when` clause in try-with block gets split and causes compiler warnings about indentation. [#1406](https://github.com/fsprojects/fantomas/issues/1406)
- Long line breaks match. [#1403](https://github.com/fsprojects/fantomas/issues/1403)
- Long line causes offside error. [#1402](https://github.com/fsprojects/fantomas/issues/1402)
- Nested matches format into something invalid. [#1400](https://github.com/fsprojects/fantomas/issues/1400)
- Shortening big `if` clause still creates compiler warnings. [#1390](https://github.com/fsprojects/fantomas/issues/1390)
- “FS0058: Possible incorrect indentation” on function composition after running Fantomas. [#1341](https://github.com/fsprojects/fantomas/issues/1341)
- Typed App followed by chained lambda should not add space. [#1448](https://github.com/fsprojects/fantomas/issues/1448)
- TypedApp should not have a space when chained. [#1447](https://github.com/fsprojects/fantomas/issues/1447)
- Unexpected newline after short match expression. [#1445](https://github.com/fsprojects/fantomas/issues/1445)
- Space after chain lambda function is not allowed. [#1440](https://github.com/fsprojects/fantomas/issues/1440)
- Formatting error with MultilineBlockBracketsOnSameColumn. [#1396](https://github.com/fsprojects/fantomas/issues/1396)
- fsharp_space_before_uppercase_invocation=true breaks method calls. [#1437](https://github.com/fsprojects/fantomas/issues/1437)
- Crash regression on 4.4.0-beta-003. [#1438](https://github.com/fsprojects/fantomas/issues/1438)
- MultiLineLambdaClosingNewline concats lambda arguments. [#1427](https://github.com/fsprojects/fantomas/issues/1427)
- `member val` causes invalid code to be generated. [#1426](https://github.com/fsprojects/fantomas/issues/1426)
- Surround return type annotations with white space [F# style guide]. [#1420](https://github.com/fsprojects/fantomas/issues/1420)
- Lists concatene onto one line invalidly. [#1405](https://github.com/fsprojects/fantomas/issues/1405)
- Accessibility modifier on record causes unindentation of following type. [#1404](https://github.com/fsprojects/fantomas/issues/1404)
- Invalid addition of a space after constructor invocation. [#1401](https://github.com/fsprojects/fantomas/issues/1401)
- "Inline" is incorrectly stripped out in FSI file. [#1399](https://github.com/fsprojects/fantomas/issues/1399)
- Multiple type checks in a `try/with` get collapsed. [#1395](https://github.com/fsprojects/fantomas/issues/1395)
- Short line length and member constraint leads to invalid code. [#1394](https://github.com/fsprojects/fantomas/issues/1394)
- Object expression newline gets added/removed. [#1388](https://github.com/fsprojects/fantomas/issues/1388)
- Arrays of constructors with lots of arguments gets dedented too much. [#1382](https://github.com/fsprojects/fantomas/issues/1382)
- Format in pre-commit hook. [#1207](https://github.com/fsprojects/fantomas/issues/1207)
- Shortening an 'if' condition causes compilation warnings about indentation. [#1374](https://github.com/fsprojects/fantomas/issues/1374)
- Some escapes are unexpectedly modified in character literal patterns. [#1372](https://github.com/fsprojects/fantomas/issues/1372)
- Fantomas formats with an error for very long DU case match. [#1364](https://github.com/fsprojects/fantomas/issues/1364)
- Fantomas errors out on `new Foo ""`. [#1363](https://github.com/fsprojects/fantomas/issues/1363)
- Aesthetics of long members in a type declaration. [#1362](https://github.com/fsprojects/fantomas/issues/1362)
- Comment on first constructor argument gets removed. [#1350](https://github.com/fsprojects/fantomas/issues/1350)
- “FS0058: Possible incorrect indentation” around if/then/else after running Fantomas. [#1349](https://github.com/fsprojects/fantomas/issues/1349)
- Failing to format file should return an exit code different than 0. [#1340](https://github.com/fsprojects/fantomas/issues/1340)
- Shorter MaxLineLength with long variable name yields invalid F# code according to fantomas. [#1241](https://github.com/fsprojects/fantomas/issues/1241)
- MultilineBlockBracketsOnSameColumn should be honored inside match block. [#1238](https://github.com/fsprojects/fantomas/issues/1238)
- Update constructor formatting to match MS Style guide. [#1359](https://github.com/fsprojects/fantomas/issues/1359)
- Violation of name-sensitive alignments. [#1358](https://github.com/fsprojects/fantomas/issues/1358)
- Pattern matching breaks code when expression is long and somewhat complex. [#1352](https://github.com/fsprojects/fantomas/issues/1352)
- Inserts extra newline everytime formatter runs. [#1346](https://github.com/fsprojects/fantomas/issues/1346)
- Functions looses space before parameter if func is defined inside method. [#1345](https://github.com/fsprojects/fantomas/issues/1345)
- Required backslash removed in string interpolation. [#1344](https://github.com/fsprojects/fantomas/issues/1344)
- Swallows comment before #nowarn directive. [#1220](https://github.com/fsprojects/fantomas/issues/1220)
- Swallows comment inside `with` block (of a try-with). [#1219](https://github.com/fsprojects/fantomas/issues/1219)
- Program.fs inside full path can lead to invalid AST. [#1337](https://github.com/fsprojects/fantomas/issues/1337)
- Formatting of long parameter lists. [#657](https://github.com/fsprojects/fantomas/issues/657)
- DotGet inside If expression not correct on second format. [#1329](https://github.com/fsprojects/fantomas/issues/1329)
- Pipe is indented too far. [#1327](https://github.com/fsprojects/fantomas/issues/1327)
- IfThenElse piped leads to invalid code. [#1324](https://github.com/fsprojects/fantomas/issues/1324)
- Multiline when condition in pattern match needs to be further indented. [#1320](https://github.com/fsprojects/fantomas/issues/1320)
- Add comma in front of expression in tuple with if/then/else. [#1319](https://github.com/fsprojects/fantomas/issues/1319)
- New line before for loop not preserved. [#1317](https://github.com/fsprojects/fantomas/issues/1317)
- Newline before set expression is lost. [#1314](https://github.com/fsprojects/fantomas/issues/1314)
- Newline after let bang is missing. [#1313](https://github.com/fsprojects/fantomas/issues/1313)
- Revisit place parameters on a new line for long definitions. [#1307](https://github.com/fsprojects/fantomas/issues/1307)
- static member should only have a single indent. [#1300](https://github.com/fsprojects/fantomas/issues/1300)
- Elmish-like syntax using yields with interspersed let statements breaks the code. [#1191](https://github.com/fsprojects/fantomas/issues/1191)
- The 'member' keyword gets deleted in 'abstract member' declarations. [#1106](https://github.com/fsprojects/fantomas/issues/1106)
- Don't indent too far. [#659](https://github.com/fsprojects/fantomas/issues/659)
- static member should only have a single indent. [#1300](https://github.com/fsprojects/fantomas/issues/1300)
- Named string argument to type provider requires a space prior to '@', which Fantomas removes. [#1209](https://github.com/fsprojects/fantomas/issues/1209)
- Don't indent too far. [#659](https://github.com/fsprojects/fantomas/issues/659)
- spaces removed from string. [#1290](https://github.com/fsprojects/fantomas/issues/1290)

## [4.3.0] - 2020-12-17

### Added

- Clarify constructors. [#1217](https://github.com/fsprojects/fantomas/issues/1217)
- MultiLineLambdaClosingNewline. [#1221](https://github.com/fsprojects/fantomas/issues/1221)
- Disable Elmish syntax. [#1198](https://github.com/fsprojects/fantomas/issues/1198)

### Changed

- Support user-provided end-of-line characters. [#1231](https://github.com/fsprojects/fantomas/issues/1231)
- Add option to make expressions multiline based on number of subexpressions rather than character length. [#1143](https://github.com/fsprojects/fantomas/issues/1143)
- Update to FCS 38. [#1240](https://github.com/fsprojects/fantomas/pull/1240)

### Fixed

- Comment after let binding breaks downstream output. [#1284](https://github.com/fsprojects/fantomas/issues/1284)
- Comments are removed before and after empty array literals. [#1281](https://github.com/fsprojects/fantomas/issues/1281)
- Use a safe filename when formatting from CodeFormatter. [#1279](https://github.com/fsprojects/fantomas/issues/1279)
- Incorrect movement of a comma. [#966](https://github.com/fsprojects/fantomas/issues/966)
- Bracket indentation is incorrect. [#1271](https://github.com/fsprojects/fantomas/issues/1271)
- tuple with match formats to invalid code. [#1269](https://github.com/fsprojects/fantomas/issues/1269)
- Incorrect movement of a comma. [#966](https://github.com/fsprojects/fantomas/issues/966)
- Not adding a space even when all SpaceBefore- settings are enabled. [#964](https://github.com/fsprojects/fantomas/issues/964)
- Multiline if condition can have incorrect indentation error. [#1267](https://github.com/fsprojects/fantomas/issues/1267)
- multiline do bang gives a warning. [#1265](https://github.com/fsprojects/fantomas/issues/1265)
- regressions. [#1264](https://github.com/fsprojects/fantomas/pull/1264)
- multiline yield bang in list should be further indented. [#1254](https://github.com/fsprojects/fantomas/issues/1254)
- Or pipe in destructured record should not be splitted. [#1252](https://github.com/fsprojects/fantomas/issues/1252)
- Swap order of private and inline. [#1250](https://github.com/fsprojects/fantomas/issues/1250)
- Comment is lost in enum. [#1247](https://github.com/fsprojects/fantomas/issues/1247)
- Nested if/else/then in short mode. [#1243](https://github.com/fsprojects/fantomas/issues/1243)
- Something doesn't add up in fix for 303. [#1093](https://github.com/fsprojects/fantomas/issues/1093)
- Fantomas format is "unstable/oscillates" after upcast operator: adds/removes empty line. [#1227](https://github.com/fsprojects/fantomas/issues/1227)
- Misplaces `=` in function signature so it's invalid F# code. [#1218](https://github.com/fsprojects/fantomas/issues/1218)
- Additional newline is added between if/elif and for loop. [#1211](https://github.com/fsprojects/fantomas/issues/1211)
- Let binding in hash directive disappears. [#1205](https://github.com/fsprojects/fantomas/issues/1205)
- Downcast operator doesn't get a new line. [#1203](https://github.com/fsprojects/fantomas/issues/1203)
- Implicit unit else results in extra lines with each reformat. [#1187](https://github.com/fsprojects/fantomas/issues/1187)
- Incorrect formatting of function parameter application with lambdas. [#1201](https://github.com/fsprojects/fantomas/issues/1201)
- Lambda functions in fluent API calls should indent further. [#970](https://github.com/fsprojects/fantomas/issues/970)
- Hard to read code when using Thoth.Json. [#685](https://github.com/fsprojects/fantomas/issues/685)
- --check should ignore the line endings. [#1196](https://github.com/fsprojects/fantomas/issues/1196)
- Format entire return type on the line. [#1181](https://github.com/fsprojects/fantomas/issues/1181)
- Only add one `in` keyword in LetOrUse. [#1176](https://github.com/fsprojects/fantomas/issues/1176)
- Multiline SynPat.Record in pattern match is formatted as a mixture of single/multiline styles. [#1173](https://github.com/fsprojects/fantomas/issues/1173)
- Inconsistent indentation of multiline records with internal keyword when fsharp_multiline_block_brackets_on_same_column is on/off. [#1171](https://github.com/fsprojects/fantomas/issues/1171)
- Lambda argument splits in awkward way. [#1164](https://github.com/fsprojects/fantomas/issues/1164)
- Multiline expression should be on next line. [#1158](https://github.com/fsprojects/fantomas/issues/1158)
- Missing in keyword makes code invalid. [#1114](https://github.com/fsprojects/fantomas/issues/1114)
- Invalid code after format. [#1032](https://github.com/fsprojects/fantomas/issues/1032)
- Space before ^ SRTP type is removed in function call. [#984](https://github.com/fsprojects/fantomas/issues/984)
- Shouldn't remove space after colon. [#908](https://github.com/fsprojects/fantomas/issues/908)
- Crash when formatting with config file. [#824](https://github.com/fsprojects/fantomas/issues/824)
- Formatting typeof generic static constraint fails to compile. [#803](https://github.com/fsprojects/fantomas/issues/803)
- Indenting of record definition when internal. [#658](https://github.com/fsprojects/fantomas/issues/658)

## [4.2.0] - 2020-09-25

### Added

- MaxDotGetExpressionWidth. [#501](https://github.com/fsprojects/fantomas/issues/501)

### Fixed

- Confusing symmetry between infix operators. [#988](https://github.com/fsprojects/fantomas/issues/988)
- Comment before closing parenthesis is lost. [#1146](https://github.com/fsprojects/fantomas/issues/1146)

## [4.1.1] - 2020-09-17

### Fixed

- No newline between module and first declaration. [#1139](https://github.com/fsprojects/fantomas/issues/1139)
- additional new lines added after each call to format. [#1137](https://github.com/fsprojects/fantomas/issues/1137)
- Generics error when breaking line. [#1134](https://github.com/fsprojects/fantomas/issues/1134)
- Comments on DUs parameterized by functions are dropped. [#1128](https://github.com/fsprojects/fantomas/issues/1128)
- Preserve underscore in number. [#1120](https://github.com/fsprojects/fantomas/issues/1120)

## [4.1.0] - 2020-09-10

### Changed

- Ignore files by `.fantomasignore` file. [#420](https://github.com/fsprojects/fantomas/issues/420)
- Limit trivia by AST MainNode name. [#992](https://github.com/fsprojects/fantomas/pull/992)
- Lead by example. [#666](https://github.com/fsprojects/fantomas/issues/666)
- Verify all unit test whether the formatted code is valid. [#842](https://github.com/fsprojects/fantomas/issues/842)

### Fixed

- Comments get dropped from the end of multi-line records. [#1124](https://github.com/fsprojects/fantomas/issues/1124)
- Functions in nested modules which follow a type consisting of only one member of a DU are un-nested from that module. [#1123](https://github.com/fsprojects/fantomas/issues/1123)
- After discriminated union in module wrongly indented. [#1122](https://github.com/fsprojects/fantomas/issues/1122)
- Extra whitespace with a type which has an attribute. [#1116](https://github.com/fsprojects/fantomas/issues/1116)
- Adds newline between comments and (all but the first) attribute. [#1108](https://github.com/fsprojects/fantomas/issues/1108)
- Extra whitespace lines added in fsi files at the end of a nested module declaration. [#1105](https://github.com/fsprojects/fantomas/issues/1105)
- Extra new line is added before attributes. [#1097](https://github.com/fsprojects/fantomas/issues/1097)
- Comments after closing brace are lost. [#1096](https://github.com/fsprojects/fantomas/issues/1096)
- Comment after Or operator lost. [#1095](https://github.com/fsprojects/fantomas/issues/1095)
- Trivia before bar is being repeated. [#1083](https://github.com/fsprojects/fantomas/issues/1083)
- Comment after arrow is being duplicated. [#1082](https://github.com/fsprojects/fantomas/issues/1082)
- Allow line break after return to avoid excessive indenting/aligning. [#1062](https://github.com/fsprojects/fantomas/issues/1062)
- Name of static members are removed/empty. [#1059](https://github.com/fsprojects/fantomas/issues/1059)
- When using parenthesis in type definition, it will sometimes keep adding additional () for each time fantomas i run. [#1057](https://github.com/fsprojects/fantomas/issues/1057)
- Multiline string in use expression. [#1055](https://github.com/fsprojects/fantomas/issues/1055)
- Issue #246 has returned in v4.0.0. [#1051](https://github.com/fsprojects/fantomas/issues/1051)
- Indentation after multiple hash directives is off. [#1026](https://github.com/fsprojects/fantomas/issues/1026)
- if/then/else indented too far. [#1054](https://github.com/fsprojects/fantomas/issues/1054)
- Single AST node should contain trivia. [#1031](https://github.com/fsprojects/fantomas/issues/1031)
- Formatter adds extra newlines between type and any subsequent val in .fsi files. [#1029](https://github.com/fsprojects/fantomas/issues/1029)
- Comments in if/then/else statements are sometimes deleted. [#1019](https://github.com/fsprojects/fantomas/issues/1019)
- Moves type name around when writing constrained type defintions. [#1018](https://github.com/fsprojects/fantomas/issues/1018)
- Line break before bracket on long method call followed by member access causes semantic change. [#994](https://github.com/fsprojects/fantomas/issues/994)
- Long union case should be split over multiple lines. [#972](https://github.com/fsprojects/fantomas/issues/972)
- FSI formatting does the wrong thing with comments on single-case DU. [#965](https://github.com/fsprojects/fantomas/issues/965)
- Invalid unit test `should break lines on multiline if conditions`. [#863](https://github.com/fsprojects/fantomas/issues/863)
- Abstract member declarations don't follow page width. [#435](https://github.com/fsprojects/fantomas/issues/435)

## [4.0.0] - 2020-08-27

### Changed

- Add initial support of String Interpolation. [#998](https://github.com/fsprojects/fantomas/issues/998)
- Extract FakeHelpers and EditorConfig to Fantomas.Extras project [#986](https://github.com/fsprojects/fantomas/issues/986)
- Update FCS to 37. [#996](https://github.com/fsprojects/fantomas/pull/996)
- Update FCS to 36. [#899](https://github.com/fsprojects/fantomas/pull/899), [#961](https://github.com/fsprojects/fantomas/pull/961)
- Replaced json configuration with .editorconfig. [#650](https://github.com/fsprojects/fantomas/issues/650)
- Sunset setting ReorderOpenDeclaration. [#645](https://github.com/fsprojects/fantomas/issues/645)
- Sunset setting KeepNewlineAfter. [#737](https://github.com/fsprojects/fantomas/issues/737)
- Renamed setting IndentSpaceNum to IndentSize. [#940](https://github.com/fsprojects/fantomas/pull/940)
- Renamed setting PageWidth to MaxLineLength. [#940](https://github.com/fsprojects/fantomas/pull/940)
- Removed all style configuration options from CLI tool. [#704](https://github.com/fsprojects/fantomas/issues/704)
- Added [Benchmarks](https://fsprojects.github.io/fantomas/). [#867](https://github.com/fsprojects/fantomas/issues/867)
- Split up setting SpaceBeforeArgument to multiple settings. [#649](https://github.com/fsprojects/fantomas/pull/649)
- SpaceBeforeParameter
- SpaceBeforeLowercaseInvocation
- SpaceBeforeUppercaseInvocation
- SpaceBeforeClassConstructor
- SpaceBeforeMember
- Increase control over length of certain code constructs. [#697](https://github.com/fsprojects/fantomas/issues/697)
- MaxRecordWidth
- MaxArrayOrListWidth
- MaxValueBindingWidth
- MaxFunctionBindingWidth
- MaxElmishWidth
- Better support for Elmish inspired code. [#922](https://github.com/fsprojects/fantomas/pull/922)

### Added

- SingleArgumentWebMode. [#927](https://github.com/fsprojects/fantomas/issues/927)
- AlignFunctionSignatureToIndentation. [#946](https://github.com/fsprojects/fantomas/issues/946)
- AlternativeLongMemberDefinitions. [#913](https://github.com/fsprojects/fantomas/issues/913)
- MultilineBlockBracketsOnSameColumn. [#453](https://github.com/fsprojects/fantomas/issues/453)
- NewlineBetweenTypeDefinitionAndMembers. [#752](https://github.com/fsprojects/fantomas/issues/752)
- KeepIfThenInSameLine. [#825](https://github.com/fsprojects/fantomas/issues/825)

### Fixed

- Comments in match statements are sometimes deleted. [#1010](https://github.com/fsprojects/fantomas/issues/1010)
- Comments on members with get/set are deleted. [#1009](https://github.com/fsprojects/fantomas/issues/1009)
- Hexadecimal numbers in enums are output as decimal numbers. [#1006](https://github.com/fsprojects/fantomas/issues/1006)
- List indentation issue. [#999](https://github.com/fsprojects/fantomas/issues/999)
- Hexadecimal numbers in match arms are output as decimal numbers. [#995](https://github.com/fsprojects/fantomas/issues/995)
- Removes the first comment above the member of the list. [#990](https://github.com/fsprojects/fantomas/issues/990)
- Brackets increased every time Fantomas is run. [#989](https://github.com/fsprojects/fantomas/issues/989)
- Bug: Hash directive in computation expression. [#977](https://github.com/fsprojects/fantomas/issues/977)
- Bug with hash directives inside a match statement. [#976](https://github.com/fsprojects/fantomas/issues/976)
- Bug with defines in record member assignment. [#968](https://github.com/fsprojects/fantomas/issues/968)
- Backquotes are stripped down from `checked`. [#937](https://github.com/fsprojects/fantomas/issues/937)
- Fantomas wraps extra set of parenthesis around parenthesis. [#921](https://github.com/fsprojects/fantomas/issues/921)
- Remove indent setting from CLI tool. [#888](https://github.com/fsprojects/fantomas/issues/888)
- Fantomas generating invalid F# when trying to format a list created with yields. [#882](https://github.com/fsprojects/fantomas/issues/882)
- Invalid unit test `method call on multiple lines`. [#862](https://github.com/fsprojects/fantomas/issues/862)
- Invalid unit test `should break on . operator and keep indentation`. [#860](https://github.com/fsprojects/fantomas/issues/860)
- Multi-line arguments to chained method calls produce invalid code. [#702](https://github.com/fsprojects/fantomas/issues/702)
- Line comment displaced from commented #-directive. [#638](https://github.com/fsprojects/fantomas/issues/638)
- \#if'd argument types are lost. [#633](https://github.com/fsprojects/fantomas/issues/633)
- \#if'd attributes moved to wrong column. [#631](https://github.com/fsprojects/fantomas/issues/631)
- Assembly attributes create over-long lines. [#629](https://github.com/fsprojects/fantomas/issues/629)
- List expression can get combined to a single line with different semantics. [#931](https://github.com/fsprojects/fantomas/issues/931)
- Additional new line inserted around attributes. [#949](https://github.com/fsprojects/fantomas/issues/949)
- `with get` removal in FSI invalid. [#945](https://github.com/fsprojects/fantomas/issues/945)
- FSI file has "abstract" stripped. [#944](https://github.com/fsprojects/fantomas/issues/944)
- Insertion of space before function application can break dot-chaining. [#943](https://github.com/fsprojects/fantomas/issues/943)
- Concatenation of lines can break operator precedence. [#942](https://github.com/fsprojects/fantomas/issues/942)
- Extra spaces inserted in record definition. [#941](https://github.com/fsprojects/fantomas/issues/941)
- Comments at the end of async blocks are deleted automatically. [#936](https://github.com/fsprojects/fantomas/issues/936)
- Newline between comments should lead to individual comments. [#920](https://github.com/fsprojects/fantomas/issues/920)
- VS Code | Extra white space added to record definition. [#910](https://github.com/fsprojects/fantomas/issues/910)
- When cutting off function invocations, should place each param in its own line (or align them to the 1st param). [#907](https://github.com/fsprojects/fantomas/issues/907)
- Try online link points to old location. [#890](https://github.com/fsprojects/fantomas/issues/890)
- Leading `|` in single-case union type with access modifier. [#889](https://github.com/fsprojects/fantomas/issues/889)
- Type constraint on a type definition causes a loss of the type definition. [#887](https://github.com/fsprojects/fantomas/issues/887)
- Fantomas removes the 'and' if there are multiple member constraints on a function declaration. [#886](https://github.com/fsprojects/fantomas/issues/886)
- Comments inside a type definition can cause issues. [#885](https://github.com/fsprojects/fantomas/issues/885)
- Long function signature should align with equal sign. [#883](https://github.com/fsprojects/fantomas/issues/883)
- Newline not preserved between let and let bang. [#879](https://github.com/fsprojects/fantomas/issues/879)
- Stackoverflow problem with let bang in match. [#876](https://github.com/fsprojects/fantomas/issues/876)
- Incorrect formatting for chained class members using Websharper. [#871](https://github.com/fsprojects/fantomas/issues/871)
- Pipe before and inside lambda leads to wrong indent of following lambda. [#870](https://github.com/fsprojects/fantomas/issues/870)
- Formatting Program.fs with `--check` fails. [#869](https://github.com/fsprojects/fantomas/issues/869)
- Possible wrong indentation for functions with parameters over multiple lines. [#868](https://github.com/fsprojects/fantomas/issues/868)
- Invalid unit test `different attributes according to defines`. [#864](https://github.com/fsprojects/fantomas/issues/864)
- Invalid unit test `record instance with inherit keyword`. [#861](https://github.com/fsprojects/fantomas/issues/861)
- Invalid unit test `should add space before type provider params`. [#859](https://github.com/fsprojects/fantomas/issues/859)
- Incorrect end of line added after "(" which makes the code not to compile. [#856](https://github.com/fsprojects/fantomas/issues/856)
- Incorrect end of line added after "(". [#855](https://github.com/fsprojects/fantomas/issues/855)
- SpaceBeforeUppercaseInvocation applied in the middle of a invocation chain. [#853](https://github.com/fsprojects/fantomas/issues/853)
- MultilineBlockBracketsOnSameColumn not working properly when calling base constructors. [#852](https://github.com/fsprojects/fantomas/issues/852)
- PageWidth not respected for member with one long parameter. [#850](https://github.com/fsprojects/fantomas/issues/850)
- Wrong indentation in member definition. [#844](https://github.com/fsprojects/fantomas/issues/844)
- Class type with long variable names results in invalid formatted F# code. [#841](https://github.com/fsprojects/fantomas/issues/841)
- Multiline let bang should have newline before. [#838](https://github.com/fsprojects/fantomas/issues/838)
- complex computation expression identifier looks off. [#835](https://github.com/fsprojects/fantomas/issues/835)
- keyword before type declaration leads to invalid F# code. [#830](https://github.com/fsprojects/fantomas/issues/830)
- Inconsistent if-then-else cut. [#825](https://github.com/fsprojects/fantomas/issues/825)
- MultilineBlockBracketsOnSameColumn=true not working on records with short names. [#823](https://github.com/fsprojects/fantomas/issues/823)
- --config fantomas-config.json gives error. [#821](https://github.com/fsprojects/fantomas/issues/821)
- multiline let bang should have a newline. [#819](https://github.com/fsprojects/fantomas/issues/819)
- Updated value not indented correctly. [#817](https://github.com/fsprojects/fantomas/issues/817)
- Comment removed in multi-case pattern matching. [#813](https://github.com/fsprojects/fantomas/issues/813)
- Wrong handling multi lines comment at the end of file after function application. [#810](https://github.com/fsprojects/fantomas/issues/810)
- Opening brace for test missing. [#806](https://github.com/fsprojects/fantomas/issues/806)
- Return attribute deleted on reformatting. [#800](https://github.com/fsprojects/fantomas/issues/800)
- Fantomas crash with evaluation of array member. [#798](https://github.com/fsprojects/fantomas/issues/798)
- Type restrictions in FSI files. [#797](https://github.com/fsprojects/fantomas/issues/797)
- AssemblyInfo.fs attributes get squashed together. [#796](https://github.com/fsprojects/fantomas/issues/796)
- Byte-order mark is stripped. [#795](https://github.com/fsprojects/fantomas/issues/795)
- Fantomas replaces "abstract" in fsi, leading to compile errors. [#794](https://github.com/fsprojects/fantomas/issues/794)
- Broken links in Readme.md. [#791](https://github.com/fsprojects/fantomas/issues/791)
- Multiline first member should not introduce initial newline. [#789](https://github.com/fsprojects/fantomas/issues/789)
- Newline added before let binding with attribute in class. [#786](https://github.com/fsprojects/fantomas/issues/786)
- Some floating-point numbers are changed. [#785](https://github.com/fsprojects/fantomas/issues/785)
- Adding newline before first comment in module. [#784](https://github.com/fsprojects/fantomas/issues/784)
- Parameter after multiline string parameter. [#783](https://github.com/fsprojects/fantomas/issues/783)
- Modulo operator misplaced. [#780](https://github.com/fsprojects/fantomas/issues/780)
- double-backtick identifier is formatted wrong when starts with non-alphanum character. [#776](https://github.com/fsprojects/fantomas/issues/776)
- Line comment after record not printed. [#774](https://github.com/fsprojects/fantomas/issues/774)
- Additional blank lines inserted after formatting. [#772](https://github.com/fsprojects/fantomas/issues/772)
- Error while formatting Fantomas unit test with compiler define. [#761](https://github.com/fsprojects/fantomas/issues/761)
- AbstractSlot with line comment is consider multi line. [#757](https://github.com/fsprojects/fantomas/issues/757)
- Missing space after multiline string. [#754](https://github.com/fsprojects/fantomas/issues/754)
- Cannot determine upper or lowercase. [#753](https://github.com/fsprojects/fantomas/issues/753)
- Feature: Add blank line between type definition and members. [#752](https://github.com/fsprojects/fantomas/issues/752)
- Default member implementation changed to member during formatting. [#742](https://github.com/fsprojects/fantomas/issues/742)
- Long function definition should put equals and body on a newline. [#740](https://github.com/fsprojects/fantomas/issues/740)
- Add extra space between prefix operator and string. [#736](https://github.com/fsprojects/fantomas/issues/736)
- MaxIfThenElseShortWidth is not respected. [#734](https://github.com/fsprojects/fantomas/issues/734)
- Shouldn't remove getters. [#733](https://github.com/fsprojects/fantomas/issues/733)
- Comment after `then` keyword gets removed. [#730](https://github.com/fsprojects/fantomas/issues/730)
- Determine if DotGet expression is upper- or lowercase. [#729](https://github.com/fsprojects/fantomas/issues/729)
- Check for Trivia content before the equals sign in let bindings. [#728](https://github.com/fsprojects/fantomas/issues/728)
- When advising user to file a bug, should mention the file it was trying to format. [#726](https://github.com/fsprojects/fantomas/issues/726)
- space removed from parameters passed to inherited class. [#720](https://github.com/fsprojects/fantomas/issues/720)
- Place parameters on a new line for very long member definitions. [#719](https://github.com/fsprojects/fantomas/issues/719)
- Exception: Unexpected scenario when formatting else if / elif. [#713](https://github.com/fsprojects/fantomas/issues/713)
- Fantomas keeps adding newlines every time you format. [#709](https://github.com/fsprojects/fantomas/issues/709)
- Duplicate spaces and lost of linecomment. [#687](https://github.com/fsprojects/fantomas/issues/687)
- Formatting of array literals of BigInteger. [#682](https://github.com/fsprojects/fantomas/issues/682)
- Hash directive not between namespace and module. [#681](https://github.com/fsprojects/fantomas/issues/681)
- Comment above static member is wrongly placed. [#680](https://github.com/fsprojects/fantomas/issues/680)
- Do not remove property setters. [#664](https://github.com/fsprojects/fantomas/issues/664)
- StringConstant printed twice. [#646](https://github.com/fsprojects/fantomas/issues/646)
- Newline after "bang" keywords in computation expressions. [#615](https://github.com/fsprojects/fantomas/issues/615)
- Incorrect indentation when folding a record update expression. [#536](https://github.com/fsprojects/fantomas/issues/536)
- Preserve comments after record. [#516](https://github.com/fsprojects/fantomas/issues/516)
- Long function signature broken into two lines. [#492](https://github.com/fsprojects/fantomas/issues/492)
- "Better" support for nesting complex expressions in async { } blocks. [#386](https://github.com/fsprojects/fantomas/issues/386)

## [3.3.0] - 2020-02-28

### Changed

- Support for `and!`. [#690](https://github.com/fsprojects/fantomas/issues/690)
- Support for new slice syntax. [#691](https://github.com/fsprojects/fantomas/issues/691)
- Support for check style flag [#642](https://github.com/fsprojects/fantomas/issues/642)
- Update FCS to 34.1 [#699](https://github.com/fsprojects/fantomas/pull/699)
- Allow to configure spaces before and after semicolon. [#653](https://github.com/fsprojects/fantomas/issues/653)
- Update README with link to YouTube videos series. [#672](https://github.com/fsprojects/fantomas/pull/672)

### Fixed

- Problem with --config and directory names containing ".". [#694](https://github.com/fsprojects/fantomas/issues/694)
- Space is removed after Foo.Create. [#676](https://github.com/fsprojects/fantomas/issues/676)
- Error in formatting nested else if construction. [#675](https://github.com/fsprojects/fantomas/issues/675)
- Unbalanced and misplaced #if directives after formatting. [#635](https://github.com/fsprojects/fantomas/issues/635)
- Stack overflow when using fantomas 3.2.0-beta-002. [#630](https://github.com/fsprojects/fantomas/issues/630)
- --help and --version return exit code 1. [#612](https://github.com/fsprojects/fantomas/issues/612)
- Line comment disappears after format. [#598](https://github.com/fsprojects/fantomas/issues/598)
- Stack overflow for global tool on OSX. [#591](https://github.com/fsprojects/fantomas/issues/591)
- Page width is not respected when formatting a function signature. [#495](https://github.com/fsprojects/fantomas/issues/495)

## [3.2.0] - 2020-02-03

### Changed

- Added support for settings configuration file. [#354](https://github.com/fsprojects/fantomas/issues/354)
- Use Argu for commandline argument parsing. [#607](https://github.com/fsprojects/fantomas/pull/607)

### Fixed

- Unicode null escapes are -still- unescaped. [#632](https://github.com/fsprojects/fantomas/issues/632)
- Back ticks are removed from enum. [#626](https://github.com/fsprojects/fantomas/issues/626)
- Pipe is removed when DU type name matches record type name. [#641](https://github.com/fsprojects/fantomas/issues/641)
- fantomas --version should return version. [#625](https://github.com/fsprojects/fantomas/issues/625)
- Extra newline between attribute and function. [#611](https://github.com/fsprojects/fantomas/issues/611)
- Invalid code produced when formatting type alias for struct tuple. [#605](https://github.com/fsprojects/fantomas/issues/605)
- Extra newlines repeatedly being added inside an object expression. [#601](https://github.com/fsprojects/fantomas/issues/601)
- Empty line added on each format. [#597](https://github.com/fsprojects/fantomas/issues/597)
- Error when formatting DU with single choice and attribute. [#596](https://github.com/fsprojects/fantomas/issues/596)
- Unwanted new line after elif expression. [#588](https://github.com/fsprojects/fantomas/issues/588)
- Unwanted new line added. [#586](https://github.com/fsprojects/fantomas/issues/586)
- Empty lines in multi-line string get moved. [#577](https://github.com/fsprojects/fantomas/issues/577)
- Error when combining #if directive with async block and let. [#576](https://github.com/fsprojects/fantomas/issues/576)
- DllImport not detected when using additional attribute. [#574](https://github.com/fsprojects/fantomas/issues/574)
- Comment in async block gets moved. [#573](https://github.com/fsprojects/fantomas/issues/573)
- Enum comments removed. [#572](https://github.com/fsprojects/fantomas/issues/572)
- Fantomas keeps adding new lines between two interface member implementations. [#569](https://github.com/fsprojects/fantomas/issues/569)
- Unindented DU case causes compile error. [#567](https://github.com/fsprojects/fantomas/issues/567)
- Erroneous whitespace in chained accessors. [#566](https://github.com/fsprojects/fantomas/issues/566)
- Comments inside type signatures break formatting. [#565](https://github.com/fsprojects/fantomas/issues/565)
- Hash symbol in signatures requires parens to remain. [#564](https://github.com/fsprojects/fantomas/issues/564)
- Stack overflow in Strict mode. [#562](https://github.com/fsprojects/fantomas/issues/562)
- Accessibility modifiers in DUs. [#561](https://github.com/fsprojects/fantomas/issues/561)
- Line comment place after lambda instead of infix function. [#559](https://github.com/fsprojects/fantomas/issues/559)
- Sequence expression inside computation expression outputs uncompilable code. [#553](https://github.com/fsprojects/fantomas/issues/553)
- Comment after [ is not preserved. [#551](https://github.com/fsprojects/fantomas/issues/551)
- Record update indentation incorrect around comments. [#537](https://github.com/fsprojects/fantomas/issues/537)
- Formatting document continuously adds new lines each time it's called. [#535](https://github.com/fsprojects/fantomas/issues/535)
- Comments like `(fun arg -> // comment` are lost. [#534](https://github.com/fsprojects/fantomas/issues/534)
- KeepNewlineAfter not respected in let binding. [#524](https://github.com/fsprojects/fantomas/issues/524)
- Improve formatting of lambda between parenthesis. [#523](https://github.com/fsprojects/fantomas/issues/523)
- Crash when using --keepNewlineAfter. [#513](https://github.com/fsprojects/fantomas/issues/513)
- Over-aggresive folding breaks nested lambda expressions. [#486](https://github.com/fsprojects/fantomas/issues/486)
- Add FormatASTRangeAsync to API. [#454](https://github.com/fsprojects/fantomas/issues/454)
- Intrinsic type extension member signatures are erased. [#413](https://github.com/fsprojects/fantomas/issues/413)
- Inconsistencies in if formatting. [#135](https://github.com/fsprojects/fantomas/issues/135)

## [3.1.0] - 2019-11-27

### Fixed

- invalid code generated after multiline string when other expressions exist on same line. [#545](https://github.com/fsprojects/fantomas/issues/545)
- Trivia before elif generates invalid code due to missing indentation. [#527](https://github.com/fsprojects/fantomas/issues/527)
- Don't add additional newline between two and blocks. [#520](https://github.com/fsprojects/fantomas/issues/520)
- Print line comment after `{` [#517](https://github.com/fsprojects/fantomas/issues/517)
- Formatting document removes '#if DEBUG' and '#endif'. [#512](https://github.com/fsprojects/fantomas/issues/512)
- Some unicode control characters are incorrectly formatted. [#506](https://github.com/fsprojects/fantomas/issues/506)
- New empty line inserted preceding module attribute. [#505](https://github.com/fsprojects/fantomas/issues/505)
- Weird indentation/breaks with lambda in pipeline. [#503](https://github.com/fsprojects/fantomas/issues/503)
- Sufficiently indent match case bodies for other indentation lengths than 4. [#502](https://github.com/fsprojects/fantomas/issues/502)
- `--noSpaceBeforeColon` doesn't work. [#499](https://github.com/fsprojects/fantomas/issues/499)
- Invalid code produced when wrapping method call to new line. [#498](https://github.com/fsprojects/fantomas/issues/498)
- Indexer usage fails to parse. [#497](https://github.com/fsprojects/fantomas/issues/497)

### Changed

- Use FCS 33.0.0. [pull/568](https://github.com/fsprojects/fantomas/pull/568)
- Use dotnet tools [pull/558](https://github.com/fsprojects/fantomas/pull/558)
- Add `--maxIfThenElseShortWidth` option, see [documentation](https://github.com/fsprojects/fantomas/blob/main/docs/Documentation.md)

## [3.0.0] - 2019-10-11

### Changed

- Use FCS 32.0.0. [490b121af427ec4f6eba94f6d6d08cf3f91e04c8](https://github.com/fsprojects/fantomas/pull/434/commits/490b121af427ec4f6eba94f6d6d08cf3f91e04c8)
- Deprecate PreserveEndOfLine feature. [#390](https://github.com/fsprojects/fantomas/issues/390)
- Upgrade to .NET Core 3.0 and deprecate dotnet-fantomas. [b13aa00a57541be5f6182dc65ee27dc81174ab15](https://github.com/fsprojects/fantomas/pull/434/commits/b13aa00a57541be5f6182dc65ee27dc81174ab15)
- F# 4.7 support. [9ab8f007446d2e8311a204a9c8a73d758a189939](https://github.com/fsprojects/fantomas/pull/434/commits/9ab8f007446d2e8311a204a9c8a73d758a189939)
- KeepNewlineAfter setting. [#449](https://github.com/fsprojects/fantomas/issues/449)
- Refactored API [#454](https://github.com/fsprojects/fantomas/issues/454)

### Fixed

- Adding parentheses around expressions can lead to incorrect indentation. [#385](https://github.com/fsprojects/fantomas/issues/385)
- Indentation removed when combining comments and compiler directives. [#382](https://github.com/fsprojects/fantomas/issues/382)
- Fantomas removes module and namespace if it is only 1 word (without dots). [#380](https://github.com/fsprojects/fantomas/issues/380)
- Indentation incorrect for code with chained fluent interface method calls. [#379](https://github.com/fsprojects/fantomas/issues/379)
- Incorrect indentation when space around delimiter is false. [#362](https://github.com/fsprojects/fantomas/issues/362)
- Meaningful spaces can be collapsed in record-with expressions. [#353](https://github.com/fsprojects/fantomas/issues/353)
- CLI arguments not accepted. [#334](https://github.com/fsprojects/fantomas/issues/334)
- Calls to constructor from inherited class leads to wrong indentation (breaks build). [#326](https://github.com/fsprojects/fantomas/issues/326)
- Indent level context lost in record initialization -- causes compilation failure. [#313](https://github.com/fsprojects/fantomas/issues/313)
- Semi-colons may or may not be insterted in list literals. [#312](https://github.com/fsprojects/fantomas/issues/312)
- Handling of blank lines is idiosyncratic. [#311](https://github.com/fsprojects/fantomas/issues/311)
- Over-length line not folded (inside #if block). [#309](https://github.com/fsprojects/fantomas/issues/309)
- With --preserverEOL, multi-line lambdas are not correctly formatted. [#307](https://github.com/fsprojects/fantomas/issues/307)
- Reformatting #if blocks controlling attributes changes the meaning of the code. [#304](https://github.com/fsprojects/fantomas/issues/304)
- Some spacing is still lost in and around #if blocks. [#303](https://github.com/fsprojects/fantomas/issues/303)
- Weird formattiing behavior. [#287](https://github.com/fsprojects/fantomas/issues/287)
- \#if blocks result in code being moved around incorrectly. [#282](https://github.com/fsprojects/fantomas/issues/282)
- Inline replacement. [#278](https://github.com/fsprojects/fantomas/issues/278)
- No new line after long name when copying record with "with". [#155](https://github.com/fsprojects/fantomas/issues/155)
- Formatting of multi-line list literals. [#133](https://github.com/fsprojects/fantomas/issues/133)
- Problems with very long lines and/or files. [#119](https://github.com/fsprojects/fantomas/issues/119)
- Adjust default configuration to be more F# idiomatic. [#61](https://github.com/fsprojects/fantomas/issues/61)
- Excessive line breaking. [#43](https://github.com/fsprojects/fantomas/issues/43)
- [Trivia] Line comment after `then` breaks code. [#451](https://github.com/fsprojects/fantomas/issues/451)
- Bug report from fantomas-ui. [#450](https://github.com/fsprojects/fantomas/issues/450)
- Publish 3.0.0 to NuGet.org with a preview flag. [#448](https://github.com/fsprojects/fantomas/issues/448)
- Include directive with `__SOURCE_DIRECTORY__` is removed and replace. [#447](https://github.com/fsprojects/fantomas/issues/447)
- Formatting if expressions not according to style-guide. [#446](https://github.com/fsprojects/fantomas/issues/446)
- PreserveEndOfLine+SpaceAroundDelimiter add an unnecessary space before closing brace. [#443](https://github.com/fsprojects/fantomas/issues/443)
- Record option with attribute gets an additional space with PreserveEndOfLine. [#442](https://github.com/fsprojects/fantomas/issues/442)
- Quotation escapes removed - Bug report from fantomas-ui. [#440](https://github.com/fsprojects/fantomas/issues/440)
- Fantomas fails in Fake script. [#439](https://github.com/fsprojects/fantomas/issues/439)
- Configuration options for "Fabulous compatibility"?. [#437](https://github.com/fsprojects/fantomas/issues/437)
- Using fantomas with dotnet-format. [#430](https://github.com/fsprojects/fantomas/issues/430)
- Change space before colon default to false. [#429](https://github.com/fsprojects/fantomas/issues/429)
- global.json specifies outdated dotnet sdk. [#426](https://github.com/fsprojects/fantomas/issues/426)
- Errors after formatting secondary constructors. [#423](https://github.com/fsprojects/fantomas/issues/423)
- Wrong attribute and xml doc placement on reformat with PreserveEOL. [#422](https://github.com/fsprojects/fantomas/issues/422)
- When running the tool for a fairly large script file (1000 lines) nothing happens. [#416](https://github.com/fsprojects/fantomas/issues/416)
- Is Fantomas still supported for VS? Couldn't find it?. [#415](https://github.com/fsprojects/fantomas/issues/415)
- the required library libhostfxr.so could not be found. [#412](https://github.com/fsprojects/fantomas/issues/412)
- Latest FCS breaks fantomas. [#410](https://github.com/fsprojects/fantomas/issues/410)
- Compiled operators names are replaced with source names. [#409](https://github.com/fsprojects/fantomas/issues/409)
- Wrong anon module formatting when filename starts with a digit. [#408](https://github.com/fsprojects/fantomas/issues/408)
- Raw method names with `/` are formatted improperly. [#406](https://github.com/fsprojects/fantomas/issues/406)
- Attributes followed by unit literals aren't formatted properly. [#405](https://github.com/fsprojects/fantomas/issues/405)
- Wrongly removed "with" for member on record, PreserveEndOfLine=true. [#388](https://github.com/fsprojects/fantomas/issues/388)
- IndentSpaceNum is ignored if PreserveEndOfLine is enable. [#387](https://github.com/fsprojects/fantomas/issues/387)
- An option to preserve empty lines between logical blocks. [#496](https://github.com/fsprojects/fantomas/issues/496)
- Bug report from fantomas-ui. [#491](https://github.com/fsprojects/fantomas/issues/491)
- `finally` is duplicated, moved. [#487](https://github.com/fsprojects/fantomas/issues/487)
- Multiple #if cases causes failure (v3.0.0 beta3 and beta4). [#484](https://github.com/fsprojects/fantomas/issues/484)
- Significant spaces lost (v3.0.0-beta4). [#483](https://github.com/fsprojects/fantomas/issues/483)
- \#if/#endif lost with v3.0.0-beta-004. [#482](https://github.com/fsprojects/fantomas/issues/482)
- Exception when code for no defines is empty. [#480](https://github.com/fsprojects/fantomas/issues/480)
- Stackoverflow exception in AstTransformer. [#479](https://github.com/fsprojects/fantomas/issues/479)
- [Trivia] Significant spacing added after let binding in function. [#478](https://github.com/fsprojects/fantomas/issues/478)
- Incorrect replacement of `override` with `member`. [#477](https://github.com/fsprojects/fantomas/issues/477)
- [Trivia] Fantomas removes the parentheses around Fable's string field access syntax. [#476](https://github.com/fsprojects/fantomas/issues/476)
- [Trivia] Additional line added after very specific case. [#475](https://github.com/fsprojects/fantomas/issues/475)
- Multiple extension members cause additional lines to be printed. [#473](https://github.com/fsprojects/fantomas/issues/473)
- Long text lines cause out of range exception in 3.0.0-beta. [#472](https://github.com/fsprojects/fantomas/issues/472)
- Class member attributes cause additional lines. [#471](https://github.com/fsprojects/fantomas/issues/471)
- 'with' incorrectly removed. [#469](https://github.com/fsprojects/fantomas/issues/469)
- Online UI tool doesn't understand F# 4.6's {| |}. [#467](https://github.com/fsprojects/fantomas/issues/467)
- Exception handling 'with' clause using drop-through is malformed. [#465](https://github.com/fsprojects/fantomas/issues/465)
- Unicode null escapes are unescaped (v3.0.0. beta1, beta2). [#464](https://github.com/fsprojects/fantomas/issues/464)
- Multiline record not on new line after DU constructor. [#462](https://github.com/fsprojects/fantomas/issues/462)
- Feature request: Prefix generic type parameters. [#460](https://github.com/fsprojects/fantomas/issues/460)
- Fantomas hangs indefinitely when run. [#459](https://github.com/fsprojects/fantomas/issues/459)
- record mutation: first field after `with` should be placed in a new line. [#457](https://github.com/fsprojects/fantomas/issues/457)
- for i in 1..-1..0 do: should add space before `-`. [#456](https://github.com/fsprojects/fantomas/issues/456)
- Incorrect handling of attributes in static method. [#452](https://github.com/fsprojects/fantomas/issues/452)

## [3.0.0-beta-006] - 2019-10-02

### Changed

- FCS 32
- Partial F# 4.7 support

## [3.0.0-beta-005] - 2019-09-27

### Changed

- Move to .NETCore 3 global tool, deprecated net461
- Deprecated dotnet-fantomas tool
- Bug fixes

## [3.0.0-beta-004] - 2019-09-18

### Changed

- Restructured library API
- Improved performance

## [3.0.0-beta-003] - 2019-09-13

### Changed

- More trivia fixes
- FCS 31

## [3.0.0-beta-002] - 2019-07-20

### Changed

- More fixes with hash directives

## [3.0.0-beta-001] - 2019-07-12

### Changed

- Use FCS 28.0.0 and net461. [#436](https://github.com/fsprojects/fantomas/pull/436)
- Deprecated `PreserveEndOfLine` setting in favor of Trivia. [#434](https://github.com/fsprojects/fantomas/pull/434)
- Added support for formatting multiple code path in defines.

## [2.9.2] - 2019-02-02

### Fixed

- PreserveEndOfLine introduces additional newlines. [#360](https://github.com/fsprojects/fantomas/issues/360)
- Extra newline is introduced when file ends with multiline comment. [#363](https://github.com/fsprojects/fantomas/issues/363)
- Fantomas shouldn't remove parens when using the dynamic operator (?). [#369](https://github.com/fsprojects/fantomas/issues/369)
- Extra semicolons in list with PreserveEndOfLine. [#371](https://github.com/fsprojects/fantomas/issues/371)
- Multiple attributes indented wrongly with PreserveEndOfLine. [#370](https://github.com/fsprojects/fantomas/issues/370)
- pattern matched unions are formatted badly. [#283](https://github.com/fsprojects/fantomas/issues/283)
- wrong indentation when accessing member of constructed record. [#383](https://github.com/fsprojects/fantomas/issues/383)
- latest fantomas breaks Falanx indentation. [#384](https://github.com/fsprojects/fantomas/issues/384)
- Recurse option with globally installed dotnet-tool traverses 'obj' directories. [#341](https://github.com/fsprojects/fantomas/issues/341)
- creates invalid F# for string handling operations. [#365](https://github.com/fsprojects/fantomas/issues/365)

### Changed

- Use qualified name for inputPath and outputPath. [#376](https://github.com/fsprojects/fantomas/pull/376)
- Added Nightly nuget feed. [#375](https://github.com/fsprojects/fantomas/pull/375)
- Moved solution file to root folder. [#377](https://github.com/fsprojects/fantomas/pull/377)
- Add support for SynExpr.Set(_,_,\_). [#368](https://github.com/fsprojects/fantomas/issues/368)
- Use FAKE 5. [#261](https://github.com/fsprojects/fantomas/issues/261)
- Added FAKE 5 sample. [#402](https://github.com/fsprojects/fantomas/issues/402)

## [2.9.1] - 2018-11-20

### Changed

- Added instructions for vscode and online website. [#333](https://github.com/fsprojects/fantomas/pull/333)
- Removed trailing spaces for each line, after formatting. [#328](https://github.com/fsprojects/fantomas/issues/328)
- Allow easy build/format/build cycle of external projects. [#337](https://github.com/fsprojects/fantomas/pull/337)
- Update to .NET Core 2.1 [#350](https://github.com/fsprojects/fantomas/issues/350)
- Removed unused open statements. [#352](https://github.com/fsprojects/fantomas/pull/352)
- Added regression test for Implicit module is added to resulting code. [#355](https://github.com/fsprojects/fantomas/pull/355)

### Fixed

- `in` is removed from binding when PreserveEndOfLine is true. [#340](https://github.com/fsprojects/fantomas/issues/340)
- unnecessary conversion from 'YieldOrReturn' to 'YieldOrReturnFrom', by update of FCS. [#339](https://github.com/fsprojects/fantomas/issues/339)
- Lazy<'T> is incorrectly rewritten. [#335](https://github.com/fsprojects/fantomas/issues/335)
- Fluent API with comments breaks code. [#331](https://github.com/fsprojects/fantomas/issues/331)
- wrong comment placement. [#289](https://github.com/fsprojects/fantomas/issues/289)

## [2.9.0] - 2018-10-17

### Changed

- Improved README. [#243](https://github.com/fsprojects/fantomas/issues/243)
- Bad split of chained method call expression. [#246](https://github.com/fsprojects/fantomas/issues/246)
- rec modifier removed for namespaces and modules. [#292](https://github.com/fsprojects/fantomas/issues/292)
- Over-enthusiastic removal of parentheses [#249](https://github.com/fsprojects/fantomas/issues/249)
- Broken reformat of "if" inside call (fantomas-tool 2.8.0) [#288](https://github.com/fsprojects/fantomas/issues/288)
- Support struct tuple. [#224](https://github.com/fsprojects/fantomas/issues/224)
- Support match! [#262](https://github.com/fsprojects/fantomas/issues/262)
- Upgrade to .NET 4.5.2 [#325](https://github.com/fsprojects/fantomas/pull/325)

### Fixed

- for AST formatting regression. [#321](https://github.com/fsprojects/fantomas/issues/321)

## [2.8.1] - 2018-09-12

### Changed

- Force parameter is -true- by default. [#267](https://github.com/fsprojects/fantomas/issues/267)
- Formatting compiler directives with inactive code is incorrect. [#270](https://github.com/fsprojects/fantomas/issues/270)
- rec keyword is removed from recursive modules [#274](https://github.com/fsprojects/fantomas/issues/274)
- Access modifiers in method signatures in signature files are not formatted correctly. [#284](https://github.com/fsprojects/fantomas/issues/284)
- `#if FOO || BAR => #if FOO` [#280](https://github.com/fsprojects/fantomas/issues/280)
- `override` becomes `member` in interface implementations. [#263](https://github.com/fsprojects/fantomas/issues/263)
- Operator >>.~ incorrectly formatted. [#291](https://github.com/fsprojects/fantomas/issues/291)
- Bad choice of line break location in boolean equality expression. [#248](https://github.com/fsprojects/fantomas/issues/248)
- Pipe operator inside quotation expression leads to wrong indentation. [#256](https://github.com/fsprojects/fantomas/issues/256)
- broken indent by pipe formatting. [#269](https://github.com/fsprojects/fantomas/issues/269)

### Fixed

- "Fantômas" mistranslation in README. [#273](https://github.com/fsprojects/fantomas/pull/273)
- for preserve EOL feature. [#275](https://github.com/fsprojects/fantomas/pull/275)

## [2.8.0] - 2018-07-07

### Changed

- Wrong indentation of `else` after comment [#241](https://github.com/dungpa/fantomas/issues/241)
- Change Content to None [#238](https://github.com/dungpa/fantomas/issues/238)
- Formatting of code with a pipe and a lambda expression [#211](https://github.com/dungpa/fantomas/issues/211)
- Added support for a global dotnet cli tool [#252](https://github.com/dungpa/fantomas/issues/252)
- Added option to preserve blank lines [#143](https://github.com/dungpa/fantomas/issues/143)

### Fixed

- for chopped of members [#239](https://github.com/dungpa/fantomas/issues/239)

## [2.7.1] - 2018-05-02

### Changed

- Hotfix for runtime problem when using dotnet cli tool

## [2.7.0] - 2018-05-02

### Changed

- Upgrade to .NET Core 2.0
- Published as `clitool`
- Upgrade to FCS 22.0.3
- Single case DUs on same line [#234](https://github.com/dungpa/fantomas/pull/234)
- Removed whitespaces around type provider arguments [#235](https://github.com/dungpa/fantomas/pull/235)

## [2.6.1] - 2017-04-22

### Changed

- Upgrade to FCS 11.0.4

## [2.5.0] - 2017-02-19

### Changed

- Upgrade to FCS 10.0.0

## [2.4.0] - 2016-10-24

### Changed

- Upgrade to FCS 8.0.0

## [2.3.0] - 2016-07-09

### Changed

- Upgrade to FCS 5.0.0

## [2.2.0] - 2016-04-24

### Changed

- Handle record types with private fields [#197](https://github.com/dungpa/fantomas/pull/197)
- Create a separate CLI NuGet package [#196](https://github.com/dungpa/fantomas/pull/196)
- Do not print out module names if not necessary [#196](https://github.com/dungpa/fantomas/pull/196)

## [2.1.0] - 2016-04-01

### Changed

- Upgrade to FCS 2.0.0.8

## [2.0.2] - 2015-11-15

### Changed

- Add a new public API using static members. Deprecate old functions.

### Fixed

- https://github.com/fsprojects/VisualFSharpPowerTools/issues/1151
- https://github.com/fsprojects/VisualFSharpPowerTools/issues/1143

## [1.11.0] - 2015-09-12

### Fixed

- https://github.com/fsprojects/VisualFSharpPowerTools/issues/366 [#177](https://github.com/dungpa/fantomas/pull/177)

### Changed

- Migrate to FCS 1.4.0.5

## [1.10.0] - 2015-08-29

### Changed

- Improve formatting of bind operator [#175](https://github.com/dungpa/fantomas/pull/175)

## [1.9.0] - 2015-08-10

### Fixed

- https://github.com/fsprojects/VisualFSharpPowerTools/issues/1050 ([#172](https://github.com/dungpa/fantomas/pull/172))

## [1.8.0-beta] - 2015-07-19

### Changed

- Migrate to F# 4.0 ([#170](https://github.com/dungpa/fantomas/pull/170))

## [1.7.0] - 2015-06-10

### Changed

- Print attributes on member arguments ([#168](https://github.com/dungpa/fantomas/pull/168))
- Do not misrecognize "then" blocks in explicit constructors ([#168](https://github.com/dungpa/fantomas/pull/168))
- Suppress whitespaces inside dot access ([#168](https://github.com/dungpa/fantomas/pull/168))
- Insert brackets around tuples in type test patterns ([#168](https://github.com/dungpa/fantomas/pull/168))

### Fixed

- desugar patterns' bug exposed by FsCheck ([#167](https://github.com/dungpa/fantomas/pull/167))

## [1.6.0] - 2014-10-25

### Changed

- Add FAKE task helper

## [1.5.0] - 2014-09-18

### Changed

- Bugfix release

## [1.4.0] - 2014-07-01

### Changed

- Bugfix release

## [1.3.0] - 2014-05-17

### Changed

- Bugfix release

## [1.2.0] - 2014-04-21

### Changed

- Bugfix release

## [1.1.0] - 2014-03-29

### Changed

- Bugfix release

## [1.0.5] - 2014-01-07

### Changed

- Fully support F# 3.1
- Compatible with F# on Mono
- Handle external functions
- Improve support of multiline strings
- Implement various bug fixes

## [1.0.4] - 2013-11-16

### Changed

- Implement various bug fixes

## [1.0.3] - 2013-10-06

### Changed

- Implement various bug fixes
- Synchronize version numbers with NuGet packages

## [0.7.1] - 2013-03-24

### Changed

- Support Visual Studio 2013 (not support F# 3.1 constructs yet)

## [0.7.0] - 2013-03-24

### Changed

- Implement formatting cursor positions
- Implement reordering of open statements
- Enhance indentation of anonymous functions
- Add line breaks for nested let bindings
- Implement various bug fixes

## [0.5.0] - 2013-03-22

### Changed

- Improve formatting of signatures
- Improve UI interaction
- Enhance spacing of function applications and arguments
- Implement various bug fixes

## [0.4.1] - 2013-03-22

### Changed

- Initial release
