---
name: challenge-change
description: Challenge a formatting change on scope, tests and where the fix sits in CodePrinter. Use before opening a pull request that touches `Fantomas.Core`, or when reviewing one.
---

# Challenge a change

A first attempt at a formatting fix usually works. What the maintainer then changes by hand is
nearly always the same: cases that repeat each other, and a fix added beside the code that should
have made the decision. Find those first.

The input is the working tree, a branch or a pull request. When you wrote the change yourself and can
start a subagent, give it this file, the diff and the text of the issue: whoever wrote the change
defends it.

Answer every point the diff touches with a finding or with the evidence that there is none, and skip
the others. "Tests pass" is no answer to any of them. Then fix what you found in your own change, or
report it when the change is someone else's.

## 1. Did a person run into this?

- **The report.** Name the issue, or the code someone was formatting. When there is neither, the
  change waits until there is: a construct nobody writes is not worth the code that handles it.
- **The output.** List every kind of input whose output changes. Each is either in the report or
  caused by the same fault. Undo the rest. A layout nobody discussed is not decided in a fix.
- **What probing finds.** Trying odd inputs is how you check a fix, and it always turns up more
  broken ones: a trivia block comment between two tokens, `indent_size = 1`. When main has the same
  bug and no user reported it, leave it, and give it one line in the pull request. What this change
  broke itself, and output that needs a second pass to settle in the reported code, you do fix. The
  reported fault in a sibling shape is in scope too (see "The same line elsewhere"), and so is
  anything a simpler, more general rule fixes along the way.

## 2. What does each case prove?

Measure it, from the root of the repository (about a minute, once the checkout has a debug build):

```bash
dotnet fsi .claude/skills/challenge-change/cases.fsx
```

That compares the working tree with where the branch left `main` of fsprojects/fantomas, as last
fetched. Pass a base and a head commit to look at something else. It switches off one piece of the
change at a time and tells which new cases notice. Its output holds candidates; you decide, and give a reason for every case you keep:

- **Two cases in one group** react to the same pieces. Keep the one from the report. A second one
  stays only for a difference the script cannot see, which you name: another mistake in the fix, one
  a person would really make, that breaks this case and not the first.
- **Another case notices all of this, and more**: the smaller case is probably covered by the larger.
  Keep the one from the report, or the larger when it needs both.
- **Same result without the change**: the case goes, unless it is the only guard on a path the change
  could have broken. Say which path.
- **Notices no piece**: the script could not compare these cases, for example because the change only
  deletes code or edits a string. Undo parts by hand and run them.
- **A piece no case notices** may not be needed. Remove it and run the whole snapshot suite. When that
  passes, leave it out, or add the case that needs it. A literal argument and one side of a `genNode`
  cannot be left out: there it only says that no case covers them.

The script only sees changed lines in `.fs` files of `Fantomas.Core`, and only snapshot cases. A clean
result says nothing about a sibling the change forgot. It has no piece for a match arm, a pattern, or a call
of another qualified name (`List.map` for `List.collect`):
before you drop a case from a group, undo each of those by hand and run the group. For unit tests, do
the same for every part of the change, with `dotnet test --filter`. A build that then fails on an
unused value (FS1182) needs that value removed too; until it builds, `--no-build` runs the old code.

An axis earns cases only when the changed code reads it. A fix that never looks at the position gets
one position, not a binding, an argument and an operator. A bracket style gets a case when it takes
a branch of its own, `indent_size` when the code counts with it.

Then check each case you keep is the right kind: when the input differs from the gold only in
something the fix does not touch (`(x:int)` for `(x: int)`), it is a negative case. Under `settings/`
that only works when no other value of the setting changes the input. Otherwise start from the layout
another value gives, so that the setting makes the only difference. "Writing a case" in
`src/Fantomas.Core.SnapshotTests/README.md` has the rules.

## 3. Is the fix in the right place in CodePrinter?

The smallest fix is the one that leaves the least to read afterwards, which is not always the
smallest diff. Read the whole function as it is now, not the diff.

- **The function that knows decides.** A flag, a style check and a wrapper in the caller mean the
  decision belongs in the callee. A fix for `struct {| source with ... |}` first did this, in the
  caller:

  ```fsharp
  if node.Struct.HasContentAfter then
      genStructPrefix +> indentSepNlnUnindent (genMultilineRecord false node)
  elif node.CopyInfo.IsSome then
      ifElseCtx
          (fun ctx -> ctx.Config.MultilineBracketStyle = Cramped)
          (genStructPrefix +> atCurrentColumnIndent (genMultilineRecord false node))
          (genStructPrefix +> genMultilineRecord true node)
  else
      genStructPrefix +> genMultilineRecord false node
  ```

  `genMultilineRecord` already branches on the style and already computes the column the copy
  expression starts on. With `indentPast targetColumn` in there, the caller became:

  ```fsharp
  genStructPrefix
  +> ifElse hasTriviaAfterStruct (indentSepNlnUnindent genRecord) genRecord
  ```

  The older correction for a small `indent_size` went away in the same edit, and `{| source with ... |}`
  between parentheses was fixed by it too.
- **One rule, or none.** After widening a branch, look for the special cases it now covers and
  remove them, with any helper that loses its last caller. A general branch beside the old specific
  ones is a change half done.
- **The condition is the reason.** Write down why the output is wrong without the fix (which token
  is offside of what, how far left an operator may start), and test for that. Then attack every
  condition in the function that compares a setting, a length or a kind of node, also one that was
  there before: find an input where it is false and the output is still wrong, and one where it is true
  and the fix was not needed. Either one means it stands in for the reason. `indent_size - 1 <=
  operator length` was a stand-in for "the operator reaches the body", and missed the bodies that
  are not one indent in.
- **A child does not know its parent.** An expression prints the same wherever it sits. When the
  surroundings need something, they add it from outside.
- **Whole levels.** `atCurrentColumn`, `atCurrentColumnIndent` and `addFixedSpaces` in new code are
  a reason to stop: lines should start on a multiple of `indent_size`
  (`docs/docs/end-users/RuleOfMultitudes.md`), and `indentPast` gets a line past a column that way.
- **Existing vocabulary.** Search `Context.fsi` for the helper before writing the check.
  Stroustrup in particular has its own (`isStroustrupStyleType`, `canSafelyUseStroustrup`). A bare
  `writerEvent`, or a walk over the writer events, belongs in `Context.fs` under a name, and a walk
  has to survive trivia in between.
- **The same line elsewhere.** When the fix replaces one call in a function, the function's other
  shapes (`fun` and `function`, with and without arguments before it) often hold the same call. Search
  the other printers of the same token or setting too, and try the reported input in each.
- **Existing nodes.** A new node type, or a second type test in `Trivia.fs`, needs a reason why a
  `SingleTextNode` cannot do it. Where trivia goes is decided in `CodePrinter.fs`, not by the node.
- **The whole node.** `genNode` around only some of what a node prints puts trivia after the rest in
  the wrong place. Compare what it wraps with the node's range.
- **Helpers.** A new top-level function has three call sites. With fewer, inline it or make it a
  local `let`. Its name says what it prints, and its doc comment makes sense without its callers.
- **Explanatory comments.** Keep the ones that give a reason the code cannot show, with the layout
  it is about. Remove the ones that repeat a function name or a condition.

## 4. Do the docs still agree?

Search `docs/docs/end-users/` for the behaviour that changed: a page that says Fantomas never does
what it now does is part of the change. Check too that the pull request and the changelog entry
describe the final version, not the first one.
