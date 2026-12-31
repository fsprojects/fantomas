# Better patterns: decisions

What `fsharp_experimental_better_patterns` does, and why, and what is still open. The flag is
temporary: once the layout settles it becomes the default and goes away.

About the examples:

- They are formatted at `max_line_length = 60`, with the default settings otherwise
  (`fsharp_multiline_bracket_style = aligned`, `indent_size = 4`) unless they say different.
- 🟦 is the default: the flag off, real output of the local build.
- ✅ is the flag on. In section 1 it shows what was decided, with every decision applied, even when
  the code does not do it yet; each decision says whether it is implemented. In section 2 it is
  real output of the local build, labelled "today".
- ❌ does not parse, with the error.
- **Expression** is what the local build does with the same code written as an expression.
- **Option** is written by hand, and parses.

## 1. Decisions made

### 1.1 Follow expressions wherever the parser allows

Implemented for what section 1 covers.

The style guide says "Pattern matching formatting should be consistent with expression formatting".
When a pattern has an expression counterpart, it takes that layout. It deviates where the parser
rejects the expression layout, and each deviation below names the error it avoids. The
deviations by choice are a single list or record in parentheses under Stroustrup, `Some([` (1.16) and
`Some({` (1.24), the parentheses around a `::` chain inside another pattern (1.17), and the
parentheses around a pattern at the top of a clause (1.18). Section 4 keeps the ones to bring to
expressions later.

Expression:

```fsharp
let x =
    SynExpr.App(
        isInfix = true,
        funcExpr =
            SynExpr.LongIdent(
                longDotId = longDotId,
                extra = extra
            ),
        argExpr = argExpr
    )
```

✅ The same shape as a pattern:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr =
        SynExpr.LongIdent(
            longDotId = longDotId
            extra = extra
        )
    argExpr = argExpr
  ) ->
    body
| _ -> ()
```

### 1.2 Respect `fsharp_multiline_bracket_style`

Implemented for what section 1 covers.

Cramped, aligned and Stroustrup each apply to patterns as they do to expressions. They start to
differ with lists (1.15, 1.16) and records (1.21 to 1.25). For named
fields whose value is not a list or record, the three give the same output.

✅ Cramped, aligned and Stroustrup alike:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr =
        SynExpr.LongIdent(
            longDotId = longDotId
            extra = extra
        )
    argExpr = argExpr
  ) ->
    body
| _ -> ()
```

### 1.3 The closer of named fields goes on a line of its own

Implemented.

A named argument list in an expression closes this way. The old layout put `)` behind the last
field (#2670).

🟦

```fsharp
match e with
| SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExprXY = arg) ->
    body
| _ -> ()
```

✅

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExprXY = arg
  ) ->
    body
| _ -> ()
```

### 1.4 A closer goes back to the start of the line its parenthesis opened on

Implemented.

This is the expression rule. In a clause there is one limit: the closer of the clause pattern on
the column of the bar (or left of it) ends the clause. So in a clause that closer never goes left of
the column after `| `. A closer inside parentheses is not limited: the open parenthesis keeps the
clause going.

✅ In a clause, the closer of the pattern goes under the start of the pattern (bar + 2):

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    argExprWithALongName = argExpr
  ) ->
    body
| _ -> ()
```

❌ The closer on the column of the bar, as the expression rule alone would put it:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    argExprWithALongName = argExpr
) ->
    body
| _ -> ()
```

```
error FS0010: Incomplete structured construct at or before this point in pattern matching.
Expected '->' or other token.
```

✅ Outside a clause (`let`, `let!`, `fun`, `member`, function parameters) there is no such limit,
and the closer goes back to the start of its line:

```fsharp
let f
    (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExprWithALongName = argExpr
    ))
    =
    body
```

### 1.5 Every bar of an or-pattern is treated like the bar of the clause

Implemented.

In the syntax tree the first `| ` belongs to the clause, and only the ones after it belong to the
or-pattern. For the layout they are the same: each alternative starts on the column after its own
`| `, and none of its lines go left of that column. So the closer of each alternative lands under
the start of that alternative, two columns right of its bar. Before, only the first alternative had
this. The closer of the second one landed on its bar, and a token on the column of a bar ends the
clause, so the result did not parse.

🟦

```fsharp
match e with
| SynExpr.App(
    isInfix = true; argExpr = argExpr; extra = extraArgument)
| SynExpr.Lambda(
    fromMethod = fromMethod; body = lambdaBody; seq = seq) ->
    body
| _ -> ()
```

✅

```fsharp
match e with
| SynExpr.App( // the bar of the clause: the first alternative starts after it
    isInfix = true
    argExpr = argExpr
    extra = extraArgument
  ) // back on the column the first alternative starts on
| SynExpr.Lambda( // a bar of the or-pattern: the second alternative starts after it
    fromMethod = fromMethod
    body = lambdaBody
    seq = seq
  ) -> // back on the column the second alternative starts on
    body
| _ -> ()
```

### 1.6 A single argument in parentheses breaks after its parenthesis

Implemented.

`Some(…)` breaks like the argument of an application. At the top of a clause a pattern in
parentheses on its own, `(…)`, breaks after its parenthesis too (1.18). A tuple in parentheses puts
one item per line.

🟦

```fsharp
match e with
| Some(SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr)) ->
    body
| (SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExprLonger = argExpr)) -> body
| _ -> ()
```

✅

```fsharp
match e with
| Some(
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    )
  ) ->
    body
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExprLonger = argExpr
    )
  ) ->
    body
| _ -> ()
```

### 1.7 A named field that does not fit behind its `=` goes on the next line

Implemented.

The value of a named argument does this in an expression, and on that line it gets the whole width
first. A record pattern cannot break after its `=` (the parser rejects it), so record fields keep
the old layout.

🟦

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr = SynExpr.LongIdent(
        longDotId = longDotId; extra = extra)
    argExpr = argExpr) -> body
| _ -> ()
```

✅

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr =
        SynExpr.LongIdent(
            longDotId = longDotId
            extra = extra
        )
    argExpr = argExpr
  ) ->
    body
| _ -> ()
```

### 1.8 With an indent of 2, what is inside the parentheses goes right of its closer

Implemented.

In a clause the closer goes two columns right of the bar, after `| `. With an indent of 2, one
indent level in from the bar is that same column, so what is inside the parentheses would line up
with the closer and with the start of the pattern, and nothing would show it is inside. So it goes
one level further, bar + 4. This holds for named fields and for a single argument in parentheses.
The closer and the body share bar + 2, as any body after `->` does at that indent.

🟦 `indent_size = 2`:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr = SynExpr.LongIdent(
      longDotId = longDotId; extra = extra)
    argExpr = argExpr) -> body
| Some(SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr)) ->
  body
| _ -> ()
```

✅ `indent_size = 2`:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr =
      SynExpr.LongIdent(
        longDotId = longDotId
        extra = extra
      )
    argExpr = argExpr
  ) ->
  body
| Some(
    SynExpr.App(
      isInfix = true
      funcExpr = funcExpr
      argExpr = argExpr
    )
  ) ->
  body
| _ -> ()
```

### 1.9 A multiline pattern puts the body on a line of its own

Implemented for a plain clause and an or-pattern. A clause with a `when` guard (2.12), a
Stroustrup body (2.2), comments before its arrow (3.1), or kept indentation in the last branch (3.2)
keeps the old clause layout for now; only its pattern is new.

**When a pattern takes more than one line, the body goes on the next line, one indent level in from
the bar, however short it is.** A body that fits behind the arrow does not stay there. A binding
does the same after a multiline signature. Where a `when` guard goes is open (2.12).

🟦

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExprLonger = argExpr) -> body
| _ -> ()
```

✅

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExprLonger = argExpr
  ) ->
    body
| _ -> ()
```

### 1.10 An or-pattern on several lines is a multiline pattern

Implemented.

As after any multiline pattern, the body goes on the next line, one indent level in from the bar,
however short it is. Behind the last alternative it reads as belonging to that alternative alone.
At the top of a clause, an or-pattern always takes more than one line (1.12), so every clause with
one moves its body. A rough count finds about 136 such clauses in our own code.

🟦

```fsharp
match e with
| SomeVeryLongUnionCaseNameNumberOne
| SomeVeryLongUnionCaseNameNumberTwo -> body
| _ -> ()
```

✅

```fsharp
match e with
| SomeVeryLongUnionCaseNameNumberOne
| SomeVeryLongUnionCaseNameNumberTwo ->
    body
| _ -> ()
```

### 1.11 `fsharp_align_function_signature_to_indentation` decides where the arrow goes

Implemented for what 1.9 covers.

After a multiline pattern, an or-pattern on several lines included, the body is on a line of its
own whatever this setting says. The setting only decides the arrow.

✅ Setting off (the default): the arrow stays behind the pattern.

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    argExprWithALongName = argExpr
  ) ->
    body
| SomeVeryLongUnionCaseNameNumberOne
| SomeVeryLongUnionCaseNameNumberTwo ->
    body
| _ -> ()
```

✅ Setting on: the arrow gets a line of its own, one indent level in from the bar, on the column of
the body.

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    argExprWithALongName = argExpr
  )
    ->
    body
| SomeVeryLongUnionCaseNameNumberOne
| SomeVeryLongUnionCaseNameNumberTwo
    ->
    body
| _ -> ()
```

This is what the setting does to the `=` of a `let` with a return type: there too, the `=` moves to
a line of its own on the column of the body. 🟦 Setting off:

```fsharp
let someFunctionName
    (firstParameter: int)
    (secondParameter: int)
    (thirdParameter: int)
    : int =
    body
```

🟦 Setting on:

```fsharp
let someFunctionName
    (firstParameter: int)
    (secondParameter: int)
    (thirdParameter: int)
    : int
    =
    body
```

A multiline `when` guard puts `->` on that column today too. For members,
`fsharp_alternative_long_member_definitions` does what this setting does for `let`.

### 1.12 At the top of a clause, every alternative of an or-pattern gets a line of its own

Already what the old layout does, so nothing to implement. However short the alternatives are,
there is no check whether they fit on one line. An or-pattern nested in parentheses, a list or a
record stays on one line when it fits (#1252).

In a long match, two short alternatives squeezed onto one line are easy to miss: the reader counts
the bars down the left, and `| A | B` looks like one case where there are two. Neither style guide
mentions or-patterns.

Considered and left alone: letting it depend on the other clauses, so that `| A | B -> x` followed
only by `| _ -> y` stays on one line. That makes one clause's layout depend on its neighbours, which
nothing else in a match does.

🟦

```fsharp
match x with
| A
| B -> body
| Some(A | B) -> body
| _ -> ()
```

✅ With the body on a line of its own after an or-pattern on several lines (1.10):

```fsharp
match x with
| A
| B ->
    body
| Some(A | B) -> body
| _ -> ()
```

### 1.13 A tuple in parentheses puts one item per line

Implemented.

A tuple in the parentheses of a case, `Case(a, b)`, that does not fit on the rest of the line breaks
after its opening parenthesis, puts one item per line, one indent level in, and closes on a line of
its own, as the arguments of a method call do. In a clause the closer goes under the start of the
pattern, two columns right of the bar. A tuple that fits stays on one line.

🟦

```fsharp
match e with
| SynExpr.App(ExprAtomicFlag.NonAtomic,
              false,
              SynExpr.Ident funcIdent,
              argumentExpression,
              range) -> body
| GetSetMember(Some(SynBinding(
                   accessibility = getterAccessibility)),
               Some(setterBinding)) -> body
| Some(a, b) -> body
| _ -> ()
```

✅

```fsharp
match e with
| SynExpr.App(
    ExprAtomicFlag.NonAtomic,
    false,
    SynExpr.Ident funcIdent,
    argumentExpression,
    range
  ) ->
    body
| GetSetMember(
    Some(SynBinding(accessibility = getterAccessibility)),
    Some(setterBinding)
  ) ->
    body
| Some(a, b) -> body
| _ -> ()
```

### 1.14 A tuple at the top of a clause and curried arguments put one item per line

Implemented.

A tuple without parentheses at the top of a clause that does not fit puts one item per line, each
where the first one starts, two columns right of the bar, after `| `. Each item is laid out as a
pattern there: its closer goes back to that column, its content one indent level in from the bar.

Curried arguments that do not fit go on lines of their own, one indent level in, as the arguments of
an application do. With an indent of 2 they go one level further, so they stand right of the name.

With `fsharp_align_function_signature_to_indentation`, as in our own code:

🟦

```fsharp
match e with
| SynExpr.Ident firstIdentifier,
  SynExpr.Ident secondIdentifier,
  SynExpr.Ident thirdIdentifier -> body
| SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr),
  SynExpr.Ident secondIdentifier -> body
| ParseArguments firstArgumentPattern secondArgumentPattern thirdArgumentPattern ->
    body
| a, b -> body
| _ -> ()
```

✅

```fsharp
match e with
| SynExpr.Ident firstIdentifier,
  SynExpr.Ident secondIdentifier,
  SynExpr.Ident thirdIdentifier
    ->
    body
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  ),
  SynExpr.Ident secondIdentifier
    ->
    body
| ParseArguments
    firstArgumentPattern
    secondArgumentPattern
    thirdArgumentPattern
    ->
    body
| a, b -> body
| _ -> ()
```

### 1.15 A list at the top of a clause takes the layout of a list expression

Implemented.

A list or array at the top of a clause that does not fit puts its items on lines of their own, one
indent level in from the bar, and its closing bracket goes back to where the list starts, two
columns right of the bar. Under Stroustrup only the bar comes before the list, and its closer cannot
go back to the bar, so it looks the same as aligned. With an indent of 2 the items go one level
further, so they stand right of the closing bracket.

Cramped keeps the items behind the opening bracket, as the cramped list expression does. A closer
inside an item goes under the start of that item.

What is inside an item is laid out as it would be anywhere else.

🟦 Every bracket style:

```fsharp
match e with
| [ SynBinding(
        headPat = SynPat.Named(ident = ident); expr = expr)
    SynBinding(
        headPat = SynPat.Named(ident = ident); expr = expr) ] ->
    body
| _ -> ()
```

✅ Aligned and Stroustrup:

```fsharp
match e with
| [
    SynBinding(
        headPat = SynPat.Named(ident = ident)
        expr = expr
    )
    SynBinding(
        headPat = SynPat.Named(ident = ident)
        expr = expr
    )
  ] ->
    body
| _ -> ()
```

✅ Cramped:

```fsharp
match e with
| [ SynBinding(
        headPat = SynPat.Named(ident = ident)
        expr = expr
    )
    SynBinding(
        headPat = SynPat.Named(ident = ident)
        expr = expr
    ) ] ->
    body
| _ -> ()
```

### 1.16 A list inside another pattern takes the layout of a list expression

Implemented.

Under aligned, a list or array inside another pattern that does not fit puts its items on lines of
their own, one indent level in from where the list starts, and its closing bracket goes back there.
That holds wherever the list is: the argument of a constructor, with or without parentheses, an
item of a tuple, a curried argument, the value of a named field, or an item of another list. With
an indent of 2 the items go two columns in.

Cramped keeps the items behind the opening bracket, as the cramped list expression does, and keeps
the layout the flag wrote before. It differs from the expression only inside an item: the fields of
`SynBinding(` go two columns in from the start of the item, where the expression puts them one
indent level in. The closer of an item goes under the start of that item, in both.

Stroustrup is the same as aligned, except where the list is the single argument of a name, with or
without parentheses, or the value of a named field. There the opening bracket stays on that line:
`Some [`, `Some([` and `bindings = [`. The items go one indent level in, and the closing bracket
goes back to where the pattern or the field starts, after `| ` at the top of a clause. With several
arguments, or a tuple in parentheses, nothing changes.

`Some [` and `bindings = [` are what the Stroustrup expression does. `Some([` is not: the expression
puts the list on a line of its own inside the parentheses. The pattern keeps the bracket on the line
anyway, because that is what users of Stroustrup expect (4.1).

A comment, directive or blank line between `]` and `)` keeps the two from closing together, and a line
comment behind `Some(`, `Some` or `bindings =` takes the rest of the line. The list then goes on a line of
its own, as with aligned brackets.

What is inside an item is laid out as it would be anywhere else. A list at the top of a clause,
also as an item of a tuple there, follows 1.15.

🟦 Every bracket style:

```fsharp
match e with
| Some([ SynExpr.Ident firstIdentifier
         SynExpr.Ident secondIdentifier
         SynExpr.Ident thirdIdentifier ]) -> body
| Some [ SynExpr.Ident firstIdentifier
         SynExpr.Ident secondIdentifier
         SynExpr.Ident thirdIdentifier ] -> body
| SynExpr.Tuple(false,
                [ SynExpr.Ident firstIdentifier
                  SynExpr.Ident secondIdentifier ],
                commaRanges,
                range) -> body
| ParseArguments [ SynExpr.Ident firstIdentifier
                   SynExpr.Ident secondIdentifier ] otherArgument ->
    body
| [ [ SynExpr.Ident firstIdentifier
      SynExpr.Ident secondIdentifier ]
    [ SynExpr.Ident thirdIdentifier ] ] -> body
| SynModuleDecl.Let(
    bindings = [ SynBinding(
                     headPat = SynPat.Named(ident = ident)
                     expr = expr) as binding ]) -> body
| _ -> ()
```

✅ Aligned:

```fsharp
match e with
| Some(
    [
        SynExpr.Ident firstIdentifier
        SynExpr.Ident secondIdentifier
        SynExpr.Ident thirdIdentifier
    ]
  ) ->
    body
| Some
    [
        SynExpr.Ident firstIdentifier
        SynExpr.Ident secondIdentifier
        SynExpr.Ident thirdIdentifier
    ] ->
    body
| SynExpr.Tuple(
    false,
    [
        SynExpr.Ident firstIdentifier
        SynExpr.Ident secondIdentifier
    ],
    commaRanges,
    range
  ) ->
    body
| ParseArguments
    [
        SynExpr.Ident firstIdentifier
        SynExpr.Ident secondIdentifier
    ]
    otherArgument ->
    body
| [
    [
        SynExpr.Ident firstIdentifier
        SynExpr.Ident secondIdentifier
    ]
    [ SynExpr.Ident thirdIdentifier ]
  ] ->
    body
| SynModuleDecl.Let(
    bindings =
        [
            SynBinding(
                headPat = SynPat.Named(ident = ident)
                expr = expr
            ) as binding
        ]
  ) ->
    body
| _ -> ()
```

✅ Cramped:

```fsharp
match e with
| Some(
    [ SynExpr.Ident firstIdentifier
      SynExpr.Ident secondIdentifier
      SynExpr.Ident thirdIdentifier ]
  ) ->
    body
| Some
    [ SynExpr.Ident firstIdentifier
      SynExpr.Ident secondIdentifier
      SynExpr.Ident thirdIdentifier ] ->
    body
| SynExpr.Tuple(
    false,
    [ SynExpr.Ident firstIdentifier
      SynExpr.Ident secondIdentifier ],
    commaRanges,
    range
  ) ->
    body
| ParseArguments
    [ SynExpr.Ident firstIdentifier
      SynExpr.Ident secondIdentifier ]
    otherArgument ->
    body
| [ [ SynExpr.Ident firstIdentifier
      SynExpr.Ident secondIdentifier ]
    [ SynExpr.Ident thirdIdentifier ] ] ->
    body
| SynModuleDecl.Let(
    bindings =
        [ SynBinding(
            headPat = SynPat.Named(ident = ident)
            expr = expr
          ) as binding ]
  ) ->
    body
| _ -> ()
```

The cramped list as an expression, for comparison. The fields of `SynBinding(` go one indent level
in from the start of the item:

```fsharp
let g =
    SynModuleDecl.Let(
        bindings =
            [ SynBinding(
                  headPat = SynPat.Named(ident = ident),
                  expr = expr
              ) ]
    )
```

✅ Stroustrup:

```fsharp
match e with
| Some([
    SynExpr.Ident firstIdentifier
    SynExpr.Ident secondIdentifier
    SynExpr.Ident thirdIdentifier
  ]) ->
    body
| Some [
    SynExpr.Ident firstIdentifier
    SynExpr.Ident secondIdentifier
    SynExpr.Ident thirdIdentifier
  ] ->
    body
| SynExpr.Tuple(
    false,
    [
        SynExpr.Ident firstIdentifier
        SynExpr.Ident secondIdentifier
    ],
    commaRanges,
    range
  ) ->
    body
| ParseArguments
    [
        SynExpr.Ident firstIdentifier
        SynExpr.Ident secondIdentifier
    ]
    otherArgument ->
    body
| [
    [
        SynExpr.Ident firstIdentifier
        SynExpr.Ident secondIdentifier
    ]
    [ SynExpr.Ident thirdIdentifier ]
  ] ->
    body
| SynModuleDecl.Let(
    bindings = [
        SynBinding(
            headPat = SynPat.Named(ident = ident)
            expr = expr
        ) as binding
    ]
  ) ->
    body
| _ -> ()
```

The Stroustrup expressions, for comparison. `Some(` puts the list on a line of its own:

```fsharp
let a =
    Some(
        [
            SynExpr.Ident firstIdentifier
            SynExpr.Ident secondIdentifier
            SynExpr.Ident thirdIdentifier
        ]
    )

let b =
    Some [
        SynExpr.Ident firstIdentifier
        SynExpr.Ident secondIdentifier
        SynExpr.Ident thirdIdentifier
    ]

let g =
    SynModuleDecl.Let(
        bindings = [
            SynBinding(
                headPat = SynPat.Named(ident = ident),
                expr = expr
            )
        ]
    )
```

### 1.17 A `::` chain puts every `::` at the start of a line

Implemented.

A `::` chain that does not fit puts every `::` at the start of a line, as the `::` expression does.
The `::` does not stay behind the closer of the item before it (`) :: rest`), and does not end the
line either: a trailing `::` parses, but no expression writes it.

At the top of a clause every `::` goes two columns right of the bar, after `| `, and each item is
laid out as a pattern there, as the items of a tuple are (1.14): its closer goes back to that
column, its content one indent level in from the bar. That holds for the item after a `::` too, so
its content is not one level in from its `::`, as in the expression. A `::` chain as an item of a
tuple there gets the same layout.

Inside another pattern every `::` goes under the first item: in `Some(`, after `bindings =`, and in
a list.

What is inside an item is laid out as it would be anywhere else: named fields, a tuple in
parentheses, a list and a record each keep their own layout.

Parentheses around a chain on its own are where the layout chooses not to follow the expression,
which keeps the opening parenthesis on the line of the first item and puts the closer of that item
and the `::` one column right of it. At the top of a clause the parentheses go on lines of their
own, as around any pattern there (1.18). Inside another pattern the opening parenthesis stays on the
line of the first item, and the closer of that item and the `::` go back to the column of the
parenthesis.

🟦

```fsharp
match e with
| x :: rest -> body
| firstIdentifier :: secondIdentifier :: thirdIdentifier :: rest ->
    body
| SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) :: rest ->
    body
| head :: SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) ->
    body
| SynExpr.App(ExprAtomicFlag.NonAtomic,
              false,
              funcExpr,
              argExpr,
              range) :: rest -> body
| SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) :: SynExpr.Lambda(
      fromMethod = fromMethod; body = lambdaBody) :: rest ->
    body
| SynExpr.App(isInfix = true; argExpr = argExpr) :: SynExpr.Lambda(
    fromMethod = fromMethod; body = lambdaBody) :: rest ->
    body
| [ SynExpr.Ident firstIdentifier
    SynExpr.Ident secondIdentifier ] :: rest -> body
| {
      FirstField = firstField
      SecondField = secondField
      ThirdField = thirdField
  } :: rest -> body
| SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) :: rest,
  otherArgument -> body
| (SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) :: rest) ->
    body
| Some(SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) :: rest) ->
    body
| ParseArguments (SynExpr.App(
                     isInfix = true
                     funcExpr = funcExpr
                     argExpr = argExpr) :: rest) otherArgument ->
    body
| SynModuleDecl.Let(
    bindings = SynBinding(
        headPat = SynPat.Named(ident = ident); expr = expr) :: rest) ->
    body
| [ SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr) :: rest
    otherList ] -> body
| _ -> ()
```

✅

```fsharp
match e with
| x :: rest -> body
| firstIdentifier
  :: secondIdentifier
  :: thirdIdentifier
  :: rest ->
    body
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  )
  :: rest ->
    body
| head
  :: SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  ) ->
    body
| SynExpr.App(
    ExprAtomicFlag.NonAtomic,
    false,
    funcExpr,
    argExpr,
    range
  )
  :: rest ->
    body
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  )
  :: SynExpr.Lambda(
    fromMethod = fromMethod
    body = lambdaBody
  )
  :: rest ->
    body
| SynExpr.App(isInfix = true; argExpr = argExpr)
  :: SynExpr.Lambda(
    fromMethod = fromMethod
    body = lambdaBody
  )
  :: rest ->
    body
| [
    SynExpr.Ident firstIdentifier
    SynExpr.Ident secondIdentifier
  ]
  :: rest ->
    body
| {
      FirstField = firstField
      SecondField = secondField
      ThirdField = thirdField
  }
  :: rest ->
    body
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  )
  :: rest,
  otherArgument ->
    body
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    )
    :: rest
  ) ->
    body
| Some(
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    )
    :: rest
  ) ->
    body
| ParseArguments
    (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    )
    :: rest)
    otherArgument ->
    body
| SynModuleDecl.Let(
    bindings =
        SynBinding(
            headPat = SynPat.Named(ident = ident)
            expr = expr
        )
        :: rest
  ) ->
    body
| [
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    )
    :: rest
    otherList
  ] ->
    body
| _ -> ()
```

Expression:

```fsharp
let fits = x :: rest

let shortItems =
    firstIdentifier
    :: secondIdentifier
    :: thirdIdentifier
    :: rest

let multilineHead =
    SynExpr.App(
        isInfix = true,
        funcExpr = funcExpr,
        argExpr = argExpr
    )
    :: rest

let multilineLast =
    head
    :: SynExpr.App(
        isInfix = true,
        funcExpr = funcExpr,
        argExpr = argExpr
    )

let positionalHead =
    SynExpr.App(
        ExprAtomicFlag.NonAtomic,
        false,
        funcExpr,
        argExpr,
        range
    )
    :: rest

let twoMultiline =
    SynExpr.App(
        isInfix = true,
        funcExpr = funcExpr,
        argExpr = argExpr
    )
    :: SynExpr.Lambda(
        fromMethod = fromMethod,
        body = lambdaBody
    )
    :: rest

let shortHead =
    SynExpr.App(isInfix = true, argExpr = argExpr)
    :: SynExpr.Lambda(
        fromMethod = fromMethod,
        body = lambdaBody
    )
    :: rest

let listHead =
    [
        SynExpr.Ident firstIdentifier
        SynExpr.Ident secondIdentifier
    ]
    :: rest

let recordHead =
    {
        FirstField = firstField
        SecondField = secondField
        ThirdField = thirdField
    }
    :: rest

let tuple =
    SynExpr.App(
        isInfix = true,
        funcExpr = funcExpr,
        argExpr = argExpr
    )
    :: rest,
    otherArgument

let inParentheses =
    (SynExpr.App(
        isInfix = true,
        funcExpr = funcExpr,
        argExpr = argExpr
     )
     :: rest)

let argument =
    Some(
        SynExpr.App(
            isInfix = true,
            funcExpr = funcExpr,
            argExpr = argExpr
        )
        :: rest
    )

let curried =
    parseArguments
        (SynExpr.App(
            isInfix = true,
            funcExpr = funcExpr,
            argExpr = argExpr
         )
         :: rest)
        otherArgument

let namedField =
    SynModuleDecl.Let(
        bindings =
            SynBinding(
                headPat = SynPat.Named(ident = ident),
                expr = expr
            )
            :: rest
    )

let listItem =
    [
        SynExpr.App(
            isInfix = true,
            funcExpr = funcExpr,
            argExpr = argExpr
        )
        :: rest
        otherList
    ]
```

Option, the parentheses inside another pattern as the expression has them, with the closer and the
`::` under the first item. It parses, and may replace today's layout later:

```fsharp
match e with
| ParseArguments
    (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
     )
     :: rest)
    otherArgument ->
    body
| _ -> ()
```

### 1.18 Parentheses around the pattern of a clause go on lines of their own

Implemented.

A clause pattern only needs parentheses around it for a type annotation: `| x: int -> x` does not
parse (the type takes `-> x` as a function type), `| (x: int) -> x` does. Anywhere else they can go,
and a multiline pattern that starts with them is a bit of a smell, so a layout that makes them stand
out is fine. Fantomas keeps them either way: it never removes parentheses.

At the top of a clause, parentheses that do not fit break after the opening one, as around the
argument of `Some(` (1.6). What is inside goes one indent level in from the bar, and the closer goes
on a line of its own, back after `| `. An expression keeps them next to what is inside, `(Some(` and
`))`, so this is a deviation by choice.

A type annotation and an `as` stay behind the closer of what is inside, `): SynExpr` and
`) as app`, and what follows them goes on the next line, one indent level in, when it does not fit
(1.19). The colon follows `fsharp_space_before_colon`. Parentheses as an item of a tuple there
get the same layout, as every item does (1.14).

Inside another pattern nothing changes: the parentheses stay next to what is inside, as they do
around an expression, and their closer goes back to the start of its line.

🟦

```fsharp
match e with
| (SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr)) ->
    body
| (SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr):
      SynExpr) -> body
| (SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) as app) ->
    body
| (firstLongIdentifier,
   secondLongIdentifier,
   thirdLongIdentifier) -> body
| ((SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr))) ->
    body
| (SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) as app),
  otherArgument -> body
| _ -> ()
```

✅

```fsharp
match e with
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    )
  ) ->
    body
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ): SynExpr
  ) ->
    body
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) as app
  ) ->
    body
| (
    firstLongIdentifier,
    secondLongIdentifier,
    thirdLongIdentifier
  ) ->
    body
| (
    (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ))
  ) ->
    body
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) as app
  ),
  otherArgument ->
    body
| _ -> ()
```

❌ A type annotation or an `as` under the start of what is inside does not parse, as a bar does not
(2.5):

```fsharp
match e with
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    )
    : SynExpr
  ) ->
    body
| _ -> ()
```

```
error FS0010: Incomplete structured construct at or before this point in pattern.
Expected ')' or other token.
```

🟦 Inside another pattern:

```fsharp
match e with
| ParseArguments (Some(SynExpr.App(
                     isInfix = true
                     funcExpr = funcExpr
                     argExpr = argExpr))) otherArgument ->
    body
| ParseArguments (SynExpr.App(
                     isInfix = true
                     funcExpr = funcExpr
                     argExpr = argExpr) as app) otherArgument ->
    body
| Some((SynExpr.App(
           isInfix = true
           funcExpr = funcExpr
           argExpr = argExpr) as app),
       otherArgument) -> body
| SynModuleDecl.Let(
    bindings = (SynBinding(
        headPat = SynPat.Named(ident = ident); expr = expr) as binding) :: rest) ->
    body
| [ (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr) as app)
    otherItem ] -> body
| _ -> ()
```

✅ Inside another pattern:

```fsharp
match e with
| ParseArguments
    (Some(
        SynExpr.App(
            isInfix = true
            funcExpr = funcExpr
            argExpr = argExpr
        )
    ))
    otherArgument ->
    body
| ParseArguments
    (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) as app)
    otherArgument ->
    body
| Some(
    (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) as app),
    otherArgument
  ) ->
    body
| SynModuleDecl.Let(
    bindings =
        (SynBinding(
            headPat = SynPat.Named(ident = ident)
            expr = expr
        ) as binding)
        :: rest
  ) ->
    body
| [
    (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) as app)
    otherItem
  ] ->
    body
| _ -> ()
```

**Expression**:

```fsharp
let namedFields =
    (SynExpr.App(
        isInfix = true,
        funcExpr = funcExpr,
        argExpr = argExpr
    ))

let typed =
    (SynExpr.App(
        isInfix = true,
        funcExpr = funcExpr,
        argExpr = argExpr
    )
    : SynExpr)

let tuple =
    (firstLongIdentifier,
     secondLongIdentifier,
     thirdLongIdentifier)

let doubleParentheses =
    ((SynExpr.App(
        isInfix = true,
        funcExpr = funcExpr,
        argExpr = argExpr
    )))

let tupleItem =
    (SynExpr.App(
        isInfix = true,
        funcExpr = funcExpr,
        argExpr = argExpr
    )),
    otherArgument

let curried =
    parseArguments
        (Some(
            SynExpr.App(
                isInfix = true,
                funcExpr = funcExpr,
                argExpr = argExpr
            )
        ))
        otherArgument

let tupleInSome =
    Some(
        (SynExpr.App(
            isInfix = true,
            funcExpr = funcExpr,
            argExpr = argExpr
        )),
        otherArgument
    )

let listItem =
    [
        (SynExpr.App(
            isInfix = true,
            funcExpr = funcExpr,
            argExpr = argExpr
        ))
        otherItem
    ]
```

### 1.19 What follows `as` goes on the next line when it does not fit

Implemented. Exceptions under Stroustrup are lists, arrays and records at the top of a clause
(1.26) and records after `as` in a single parenthesized argument (1.27).
In the pattern of a `let` the shape is open (2.8).

What comes after `as` is usually a name, but it can be a whole pattern. When it does not fit on the
rest of the line, or goes over several lines, `as` ends the line and what follows goes on the next
line, one indent level in from the start of the line the pattern before `as` starts on, as the value
of a named field does (1.7) and the type of an annotation already did. What fits stays behind `as`,
`) as app`. At the top of a clause that is one indent level in from the bar. With an indent of 2
that would be the column the pattern starts on, after `| `, so there it goes one level further.
An `as` that is an item of a tuple there gets the same layout, as every item does (1.14). So does an
`as` at the head of a `::` chain: `x as a :: rest` is `(x as a) :: rest`, so what follows `as` is
`a`, not `a :: rest`.

🟦

```fsharp
match e with
| Some(SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) as app) ->
    body
| Some(SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) as someVeryLongAliasThatDoesNotFitBehindTheCloserOfThePattern) ->
    body
| Some(SynExpr.Ident identifier as SynExpr.App(ExprAtomicFlag.NonAtomic,
                                               false,
                                               funcExpr,
                                               argExpr,
                                               range)) ->
    body
| Some(SynExpr.Ident someLongIdentifierName as someEvenLongerAliasForTheWholeThing) ->
    body
| _ -> ()
```

✅

```fsharp
match e with
| Some(
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) as app
  ) ->
    body
| Some(
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) as
        someVeryLongAliasThatDoesNotFitBehindTheCloserOfThePattern
  ) ->
    body
| Some(
    SynExpr.Ident identifier as
        SynExpr.App(
            ExprAtomicFlag.NonAtomic,
            false,
            funcExpr,
            argExpr,
            range
        )
  ) ->
    body
| Some(
    SynExpr.Ident someLongIdentifierName as
        someEvenLongerAliasForTheWholeThing
  ) ->
    body
| _ -> ()
```

✅ In parentheses at the top of a clause (1.18):

```fsharp
match e with
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) as
        someVeryLongAliasThatDoesNotFitBehindTheCloserOfThePattern
  ) ->
    body
| _ -> ()
```

🟦 At the top of a clause, every style. The pattern after `as` lines up behind its opening
parenthesis:

```fsharp
match e with
| SynExpr.App(ExprAtomicFlag.NonAtomic,
              false,
              funcExpr,
              argExpr,
              range) as application -> body
| SynExpr.Ident identifier as SynExpr.App(ExprAtomicFlag.NonAtomic,
                                          false,
                                          funcExpr,
                                          argExpr,
                                          range) -> body
| SynExpr.Ident someLongIdentifierName as someEvenLongerAliasForTheWholeThing ->
    body
| _ -> ()
```

✅ At the top of a clause:

```fsharp
match e with
| SynExpr.App(
    ExprAtomicFlag.NonAtomic,
    false,
    funcExpr,
    argExpr,
    range
  ) as application ->
    body
| SynExpr.Ident identifier as
    SynExpr.App(
        ExprAtomicFlag.NonAtomic,
        false,
        funcExpr,
        argExpr,
        range
    ) ->
    body
| SynExpr.Ident someLongIdentifierName as
    someEvenLongerAliasForTheWholeThing ->
    body
| SynExpr.Ident x as y -> body
| _ -> ()
```

✅ At the top of a clause, with an indent of 2:

```fsharp
match e with
| SynExpr.App(
    ExprAtomicFlag.NonAtomic,
    false,
    funcExpr,
    argExpr,
    range
  ) as application ->
  body
| SynExpr.Ident identifier as
    SynExpr.App(
      ExprAtomicFlag.NonAtomic,
      false,
      funcExpr,
      argExpr,
      range
    ) ->
  body
| SynExpr.Ident someLongIdentifierName as
    someEvenLongerAliasForTheWholeThing ->
  body
| SynExpr.Ident x as y -> body
| _ -> ()
```

❌ In parentheses, `as` under the start of the pattern it follows does not parse, as a bar does not
(2.5):

```fsharp
match e with
| Some(
    SynExpr.Ident someLongIdentifierName
    as someEvenLongerAliasForTheWholeThing
  ) ->
    body
| _ -> ()
```

```
error FS0010: Incomplete structured construct at or before this point in pattern.
Expected ')' or other token.
```

### 1.20 The only clause of a `with` keeps going without a bar

Implemented.

The only clause of a `with` goes without a bar, as the Microsoft guide asks: "Add a `|` for each
clause, except when there is only a single clause". Its pattern cannot be laid out from a bar
then. With the content one level in from `with` and the closer two columns right of it, as after
a bar (1.4), the closer lands left of the pattern, which does not parse. ❌:

```fsharp
try
    body
with SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  ) -> // <- the closer at W+2, three columns left of the pattern
    handler
```

```
error FS0010: Incomplete structured construct at or before this point in pattern matching.
Expected '->' or other token.
```

A closer may start one column left of the pattern, no further: with `with` at column W the pattern
starts at W+5, so the closer goes at W+4 or right of it. The pattern steps in by whole indent levels
until its closer is there, and what is inside goes one level further in. Every line then starts on
a multiple of the indent size: W+4 and W+8 with an indent of 4, W+4 and W+6 with 2, W+6 and W+9
with 3.

🟦

```fsharp
try
    body
with SynExpr.App(
         isInfix = true
         funcExpr = funcExpr
         argExpr = argExpr) ->
    handler
```

✅

```fsharp
try
    body
with SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) ->
    handler
```

Parentheses around the whole pattern stay next to what is inside, `with (SynExpr.App(` and `))`,
as around an expression. Putting them on lines of their own at the top of a clause (1.18) is a
choice for a clause with a bar, and is not carried over. ✅:

```fsharp
try
    body
with (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    )) ->
    handler
```

When trivia puts the pattern on a line of its own, it starts on the column of `with`. It gets no bar
either, though the flag off adds one there. Its closer goes back to that column, and what is inside
goes one level in.

🟦

```fsharp
try
    body
with
// trivia
| SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) ->
    handler
```

✅

```fsharp
try
    body
with
// trivia
SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
) ->
    handler
```

### 1.21 A Stroustrup record that is the single argument of a name opens on that line

Implemented.

With `fsharp_multiline_bracket_style = stroustrup`, a record that is the single argument of a name
keeps its brace on that line, `Some {`. That is what the Stroustrup expression does, and what a list
in the same place does, `Some [` (1.16). The fields go one indent level in, and `}` goes back to
where the pattern starts, after `| ` at the top of a clause. Aligned and cramped put the record on
the next line, as they do for an expression.

A comment or directive on the line above the bracket or brace takes it off that line. The list or
record then goes one indent level in, as with aligned brackets.

In parentheses, `Some({`, the same goes for the brace (1.24).

🟦 Stroustrup:

```fsharp
match e with
| Some {
           FieldName = fieldName
           Expr = Some fieldExpression
           Range = range
       } -> body
| _ -> ()
```

✅ Stroustrup:

```fsharp
match e with
| Some {
    FieldName = fieldName
    Expr = Some fieldExpression
    Range = range
  } ->
    body
| _ -> ()
```

✅ Aligned, for comparison:

```fsharp
match e with
| Some
    {
        FieldName = fieldName
        Expr = Some fieldExpression
        Range = range
    } ->
    body
| _ -> ()
```

### 1.22 A Stroustrup record that is the value of a named field opens on the line of the field

Implemented.

With `fsharp_multiline_bracket_style = stroustrup`, a record that is the value of a named field keeps
its brace on the line of the field, `copyInfo = {`. That is what the Stroustrup expression does, and
what a list in the same place does, `exprs = [` (1.16). The record's fields go one indent level in
from the named field, and `}` goes back to where that field starts. Aligned and cramped put the
record on the next line, as they do for an expression.

A comment or directive on the line above the brace takes it off that line. The record then goes one
indent level in, as with aligned brackets.

🟦 Stroustrup:

```fsharp
match e with
| SynExpr.Record(
    copyInfo = {
                   FieldName = fieldName
                   Expr = Some fieldExpression
                   Range = range
               }) -> body
| _ -> ()
```

✅ Stroustrup:

```fsharp
match e with
| SynExpr.Record(
    copyInfo = {
        FieldName = fieldName
        Expr = Some fieldExpression
        Range = range
    }
  ) ->
    body
| _ -> ()
```

### 1.23 The fields of a Stroustrup record inside another record go one indent level in from its field

Implemented.

With `fsharp_multiline_bracket_style = stroustrup`, a record that is the value of a field of another
record is laid out as the value of a named field is (1.22): its fields go one indent level in from the
field that holds it, and `}` goes back to where that field starts. The Stroustrup expression does the
same. Lined up after the brace, every line of the inner record would move when the field gets another
name.

The brace has no other place to go: a record pattern cannot break after its `=`, the parser rejects it.
This holds wherever the outer record is, also at the top of a clause (1.25).

Aligned and cramped are not covered. There the fields of the inner record still line up after its brace.

🟦 Stroustrup:

```fsharp
match e with
| Some {
           Inner = {
                       FieldName = fieldName
                       Expr = Some fieldExpression
                       Range = range
                   }
           Other = other
       } -> body
| _ -> ()
```

✅ Stroustrup:

```fsharp
match e with
| Some {
    Inner = {
        FieldName = fieldName
        Expr = Some fieldExpression
        Range = range
    }
    Other = other
  } ->
    body
| _ -> ()
```

### 1.24 A Stroustrup record in the parentheses of a name opens on that line

Implemented.

With `fsharp_multiline_bracket_style = stroustrup`, a record that is the single argument of a name, in
parentheses, keeps its brace on that line, `Some({`, and closes with `})`. A list in the same place does
this, `Some([` (1.16), and so does the record without parentheses, `Some {` (1.21): the parentheses
change nothing else.

The expression puts the record on a line of its own inside the parentheses. This deviates by choice, as
`Some([` does (4.1).

What keeps a list off that line does the same for the record: trivia above the brace, trivia between `}`
and `)`, and a line comment behind `Some(` (1.16). With several arguments, or a tuple in parentheses, nothing changes.

🟦 Stroustrup:

```fsharp
match e with
| Some({
           FieldName = fieldName
           Expr = Some fieldExpression
           Range = range
       }) -> body
| _ -> ()
```

✅ Stroustrup:

```fsharp
match e with
| Some({
    FieldName = fieldName
    Expr = Some fieldExpression
    Range = range
  }) ->
    body
| _ -> ()
```

### 1.25 A record at the top of a clause puts its fields one indent level in from the bar

Implemented.

With aligned and Stroustrup brackets, a record at the top of a clause that does not fit is laid out as a
list there is (1.15): its fields go on lines of their own, one indent level in from the bar, and `}` goes
back to where the record starts, two columns right of the bar. With the flag off, the fields go one level
in from the brace, which is six columns from the bar. With an indent of 2 the fields go two levels in,
right of the closing brace.

That follows the rule of multitudes, and what is inside a field over several lines then starts on whole
levels too. The same goes for a record that is an item of a tuple or of a `::` chain there, or that comes
before `as`.

Cramped keeps the fields behind `{ `, as the cramped record expression does. A record that is the pattern
of the only clause of a `with` is left as it was: an exception is never a bare record.

🟦 Aligned and Stroustrup:

```fsharp
match e with
| {
      FieldName = fieldName
      Expr = Some fieldExpression
      Range = range
  } -> body
| {
      FieldName = SynLongIdent(
          id = [ fieldIdentifier ]
          dotRanges = []
          trivia = trivia)
      Range = range
  } -> body
| _ -> ()
```

✅ Aligned and Stroustrup:

```fsharp
match e with
| {
    FieldName = fieldName
    Expr = Some fieldExpression
    Range = range
  } ->
    body
| {
    FieldName = SynLongIdent(
        id = [ fieldIdentifier ]
        dotRanges = []
        trivia = trivia
    )
    Range = range
  } ->
    body
| _ -> ()
```

✅ Cramped:

```fsharp
match e with
| { FieldName = fieldName
    Expr = Some fieldExpression
    Range = range } ->
    body
| { FieldName = SynLongIdent(
        id = [ fieldIdentifier ]
        dotRanges = []
        trivia = trivia
    )
    Range = range } ->
    body
| _ -> ()
```

### 1.26 A Stroustrup list or record opens beside `as` at the top of a clause

Implemented.

At the top of a clause, lists and records open beside `as`, just as they do after a name
or a named field. Where a record gives `Some {` or `field = {` (1.21, 1.22), a list gives
`Some [` or `field = [` (1.16). The same goes for `as {` and `as [`. Arrays follow lists.

What fits there stays on one line. Otherwise the items and closing bracket go where they
do at the start of a clause (1.15, 1.25). The opening bracket stays with `as` even if it
takes the line past the width limit or the pattern would fit in one piece on the next line.
As after a name, trivia before the bracket can still force a line break.

🟦 Stroustrup:

```fsharp
match e with
| SynExpr.Ident someLongIdentifierName as {
                                              FirstField = firstField
                                              SecondField = secondField
                                          } -> body
| SynExpr.Ident someLongIdentifierName as [ firstLongIdentifier
                                            secondLongIdentifier
                                            third ] -> body
| _ -> ()
```

✅ Stroustrup:

```fsharp
match e with
| SynExpr.Ident someLongIdentifierName as {
    FirstField = firstField
    SecondField = secondField
  } ->
    body
| SynExpr.Ident someLongIdentifierName as [
    firstLongIdentifier
    secondLongIdentifier
    third
  ] ->
    body
| _ -> ()
```

### 1.27 A Stroustrup record opens beside `as` in a single parenthesized argument

Implemented.

Wrapping `trip as { ... }` in `Some(...)` keeps the brace beside `as`, as at the top of
a clause (1.26). The fields go one indent level in from `trip`. The closing brace goes
back to `trip` and the closing parenthesis to `Some`. Trivia before the brace can still
put it on the next line.

🟦 Stroustrup, `fsharp_max_record_width = 40`:

```fsharp
let route value =
    match value with
    | Some(trip as {
                       Origin = "York"
                       Destination = "London"
                   }) -> Some trip
    | _ -> None
```

✅ Stroustrup, `fsharp_max_record_width = 40`:

```fsharp
let route value =
    match value with
    | Some(
        trip as {
            Origin = "York"
            Destination = "London"
        }
      ) ->
        Some trip
    | _ -> None
```

## 2. Decisions still to make

Some patterns ask two questions, and the answers may differ: a. how the pattern looks inside another
pattern, and b. how it looks as the pattern of a clause, right after `| `. There its own closer
cannot go back to the column of the bar, where it would end the clause.

### 2.1 Does the arrow keep borrowing `fsharp_align_function_signature_to_indentation`?

With the setting on, the arrow after a multiline pattern gets a line of its own, on the column of
the body:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    argExpr = argExpr
  )
    ->
    body
| _ -> ()
```

With it off, the arrow stays behind the closer (`) ->`) and the body goes on the next line.

The setting's name says nothing about patterns. The other way is a setting of its own for the
arrow.

### 2.2 Does a Stroustrup body open on the line of the arrow after a multiline pattern?

A multiline pattern puts its body on a line of its own. A clause with a Stroustrup body keeps the
old clause layout for now, so its body still opens behind the arrow: `) -> {`.

✅ Stroustrup, today. The body opens behind the arrow, as it does after a pattern on one line:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  ) -> {
    Name = funcExpression
    Argument = argumentExpression
    Range = range
  }
| _ -> ()
```

Option A, keep `) -> {` (as above). A binding keeps `= {` after a multiline signature (🟦,
Stroustrup):

```fsharp
let someFunctionName
    (firstParameter: int)
    (secondParameter: int)
    (thirdParameter: int)
    = {
    A = firstParameter
    B = secondParameter
}
```

Option B, the body on a line of its own, as every other body after a multiline pattern:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    argExpr = argExpr
  ) ->
    {
        Name = funcExpression
        Argument = argumentExpression
        Range = range
    }
| _ -> ()
```

### 2.5 Or-patterns inside another pattern

At the top of a clause every alternative of an or-pattern gets a line of its own, with its bar.
Anywhere else an or-pattern is inside another pattern: in parentheses (which is also how it appears
in a `let`, a lambda or a curried argument), in a named field, or as an item of a list. These are
one question, and one answer for all of them is the goal.

#### In parentheses and named fields

An or-pattern inside another pattern still has its legacy layout: the second alternative starts
behind the first, on the same line. A named field takes an or-pattern without parentheses. An
argument in parentheses, as after `Some`, has them anyway.

✅ Today, with a named field and without:

```fsharp
match e with
| SynExpr.App(
    funcExpr =
        SynExpr.Ident identifierOne | SynExpr.LongIdent(
            longDotId =
                SynLongIdent([ identifierOne ], _, _)
        )
  ) ->
    body
| Some(
    SynExpr.Ident identifierOne | SynExpr.LongIdent(
        longDotId = SynLongIdent([ identifierOne ], _, _)
    )
  ) ->
    body
| _ -> ()
```

Parentheses around the pattern of a clause break as `Some(` does (1.18), so an or-pattern in them
gets the same answer. ✅ Today:

```fsharp
match e with
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) | SynExpr.Ident identifier
  ) ->
    body
| _ -> ()
```

When the second alternative is the one that breaks, its argument goes away from its name.
🟦:

```fsharp
match e with
| (SynExpr.Ident someLongIdentifierName | SynExpr.Const someOtherIdentifierName) ->
    body
| _ -> ()
```

✅ Today:

```fsharp
match e with
| (
    SynExpr.Ident someLongIdentifierName | SynExpr.Const
        someOtherIdentifierName
  ) ->
    body
| _ -> ()
```

Option A, every alternative on a line of its own, its bar under the first alternative, as the
alternatives of a clause line up under one another. In a named field this parses:

```fsharp
match e with
| SynExpr.App(
    funcExpr =
        SynExpr.Ident identifierOne
        | SynExpr.LongIdent(
            longDotId = SynLongIdent([ identifierOne ], _, _)
          )
  ) ->
    body
| _ -> ()
```

❌ In parentheses a bar under the first alternative does not parse:

```fsharp
match e with
| Some(
    SynExpr.Ident identifierOne
    | SynExpr.LongIdent(
        longDotId = SynLongIdent([ identifierOne ], _, _)
      )
  ) ->
    body
| _ -> ()
```

```
error FS0010: Incomplete structured construct at or before this point in pattern.
Expected ')' or other token.
```

Option B (to revisit), every bar two columns right of the first alternative. The other alternatives
then start a whole indent level in from the first, and what is nested inside them lays out from
there in whole indent levels again. This parses in a named field and in parentheses:

```fsharp
match e with
| SynExpr.App(
    funcExpr =
        SynExpr.Ident identifierOne
          | SynExpr.LongIdent(
                longDotId =
                    SynLongIdent(
                        [ identifierOne ],
                        _,
                        _
                    )
            )
  ) ->
    body
| Some(
    SynExpr.Ident identifierOne
      | SynExpr.LongIdent(
            longDotId =
                SynLongIdent(
                    [ identifierOne ],
                    _,
                    _
                )
        )
  ) ->
    body
| _ -> ()
```

To settle with B:

- In parentheses the bar has to be right of the first alternative. One column right parses too; two
  columns put the other alternatives on a whole indent level.
- The first alternative stands a level left of the others.
- Where the closer of `SynExpr.LongIdent(` goes. Above it goes under its own alternative, as an
  alternative after the bar of a clause does. Under the bar or under the first alternative parse
  too.

#### In a list

🟦 A list of one or-pattern puts each alternative on a line of its own, its bar one column right of
the item. An or-pattern next to other items does the same, and the result does not parse:

```fsharp
match e with
| [ SynExpr.Ident firstIdentifier
     | SynExpr.Ident secondIdentifier
     | SynExpr.Ident thirdIdentifier ] -> body
| [ SynExpr.Ident firstIdentifier
    | SynExpr.Ident secondIdentifier
    SynExpr.Ident thirdIdentifier ] -> body
| _ -> ()
```

```
(6,4) Unexpected symbol '|' in pattern. Expected ']' or other token.
```

✅ Today, cramped. A list of one or-pattern keeps the layout above. Next to other items, the
alternatives stay on one line, and a name splits from its argument when they do not fit:

```fsharp
match e with
| [ SynExpr.Ident firstIdentifier
     | SynExpr.Ident secondIdentifier
     | SynExpr.Ident thirdIdentifier ] ->
    body
| [ SynExpr.Ident firstIdentifier | SynExpr.Ident
        secondIdentifier
    SynExpr.Ident thirdIdentifier ] ->
    body
| _ -> ()
```

✅ Today, aligned and Stroustrup. The alternatives stay on one line in both lists:

```fsharp
match e with
| [
    SynExpr.Ident firstIdentifier | SynExpr.Ident
        secondIdentifier | SynExpr.Ident thirdIdentifier
  ] ->
    body
| [
    SynExpr.Ident firstIdentifier | SynExpr.Ident
        secondIdentifier
    SynExpr.Ident thirdIdentifier
  ] ->
    body
| _ -> ()
```

### 2.7 When `pattern ->` does not fit

Today only the pattern is measured. Here it fits on the line, but the arrow behind it goes past the
width (63 columns of 60).

✅ Today:

```fsharp
match e with
| SynExpr.App(isInfix = true; funcExpr = f; argExpr = argEx) ->
    body
| _ -> ()
```

Option, the arrow counts towards the width, so the pattern takes its long form, and the body goes on
a line of its own as after any multiline pattern. `pattern-layout-walkthrough.md` proposes this as
its rule 6:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr = f
    argExpr = argEx
  ) ->
    body
| _ -> ()
```

It measures every clause pattern a second time, which needs a benchmark.

Option, the pattern stays on one line and only the arrow moves: it goes on a line of its own, one
indent level in from the bar, on the column of the body. The pattern is not laid out again, only the
arrow is measured:

```fsharp
match e with
| SynExpr.App(isInfix = true; funcExpr = f; argExpr = argEx)
    ->
    body
| _ -> ()
```

Our own code has a clause like this in `ASTTransformer.fs`: the pattern ends on column 120 and the
arrow behind it reaches 123.

```fsharp
    | SynExpr.ObjExpr(t, eio, withKeyword, bd, members, ims, StartRange 3 (mNew, _), StartEndRange 1 (mOpen, _, mClose)) ->
```

### 2.8 The shape of a `let` binding with a multiline pattern

✅ Today. The pattern breaks behind the `let`:

```fsharp
let mutable (CaseName(
    firstArgumentPattern,
    secondArgumentPatternXYZ
)) =
    x

let (SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
    range = range
)) =
    x
```

`pattern-layout-walkthrough.md` (its section 6) proposes another shape. The pattern goes on a line
of its own, one level in, and only breaks when it does not fit there. The `=` and the body follow on that column, as they do
for a function with parameters today (✅):

```fsharp
let f
    (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExprWithALongName = argExpr
    ))
    =
    body
```

Option:

```fsharp
let mutable
    (CaseName(firstArgumentPattern, secondArgumentPatternXYZ))
    =
    x

let
    (SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
        range = range
    ))
    =
    x
```

What follows `as` that does not fit goes on the next line, one indent level in (1.19). In a `let`
that is the column of the body. ✅ Today:

```fsharp
let (SynExpr.Ident someLongIdentifierName as
    someEvenLongerAliasForTheWholeThing) =
    e
```

Option, two levels in, so it stays off the column of the body:

```fsharp
let (SynExpr.Ident someLongIdentifierName as
        someEvenLongerAliasForTheWholeThing) =
    e
```

### 2.11 Update `pattern-layout-walkthrough.md`

Once the layout settles, so it describes what was built.

### 2.12 `when` guards

A guard sits between the pattern and the arrow, so it meets every decision about the pattern and the
body. Three situations: a short guard after a multiline pattern, a guard that does not fit after a
short pattern, and a guard that does not fit after a multiline pattern. Whatever the guard does, the
body already goes on a line of its own after a multiline pattern or a guard that breaks.

🟦

```fsharp
match e with
| SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) when
    isInfix
    ->
    body
| SynExpr.Ident ident when
    ident.idText.StartsWith("op_")
    && not (isOperatorWithoutSpace ident.idText)
    ->
    body
| SynExpr.App(
    isInfix = true; funcExpr = funcExpr; argExpr = argExpr) when
    funcExpr.Range.StartLine <> argExpr.Range.EndLine
    && isInfix
    ->
    body
| _ -> ()
```

✅ Today. A clause with a guard keeps the old clause layout; only its pattern is new. So a short
guard and a short body stay behind the closer. A guard that does not fit breaks after `when`, its
condition one level in from the bar, and the arrow gets a line of its own on the column of the body:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  ) when isInfix -> body
| SynExpr.Ident ident when
    ident.idText.StartsWith("op_")
    && not (isOperatorWithoutSpace ident.idText)
    ->
    body
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  ) when
    funcExpr.Range.StartLine <> argExpr.Range.EndLine
    && isInfix
    ->
    body
| _ -> ()
```

Expression. The closest counterpart is the condition of an `if`. It goes on lines of its own one
level in, and `then` goes back to the column of `if`:

```fsharp
let x =
    if
        ident.idText.StartsWith("op_")
        && not (isOperatorWithoutSpace ident.idText)
    then
        body
    else
        other
```

Option A, what the flag does today (✅ above), except that the body after a multiline pattern goes
on a line of its own, as in any other clause:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  ) when isInfix ->
    body
| _ -> ()
```

Option B, as today, but the arrow after a guard that does not fit goes back under the start of the
pattern, as `then` goes back to the column of `if`. The arrow then separates the guard from the
body, and the body stands out one level further in:

```fsharp
match e with
| SynExpr.Ident ident when
    ident.idText.StartsWith("op_")
    && not (isOperatorWithoutSpace ident.idText)
  ->
    body
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  ) when
    funcExpr.Range.StartLine <> argExpr.Range.EndLine
    && isInfix
  ->
    body
| _ -> ()
```

Option C, after a multiline pattern `when` starts a line of its own, one level in from the bar, and
a guard that does not fit goes one level further in. The arrow goes on the column of `when`:

```fsharp
match e with
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  )
    when isInfix
    ->
    body
| SynExpr.App(
    isInfix = true
    funcExpr = funcExpr
    argExpr = argExpr
  )
    when
        funcExpr.Range.StartLine <> argExpr.Range.EndLine
        && isInfix
    ->
    body
| _ -> ()
```

Also open: with `fsharp_align_function_signature_to_indentation` on, the arrow after a multiline
pattern gets a line of its own. Whether a short guard then stays behind the closer (`) when
isInfix`) or moves with the arrow is part of this choice.

#### The only clause of a `with`

The only clause of a `with`, without a bar (1.20), is printed by its own code, apart from the clauses
of a `match`. Whatever 2.12 decides does not reach it on its own: that code needs the same change.

🟦

```fsharp
try
    body
with SynExpr.App(
         isInfix = true
         funcExpr = funcExpr
         argExpr = argExpr) when isInfix ->
    handler

try
    body
with SynExpr.Ident ident when
    ident.idText.StartsWith("op_")
    && not (isOperatorWithoutSpace ident.idText) ->
    handler

try
    body
with SynExpr.App(
         isInfix = true
         funcExpr = funcExpr
         argExpr = argExpr) when
    funcExpr.Range.StartLine <> argExpr.Range.EndLine
    && isInfix ->
    handler
```

✅ Today. It differs from a `match` clause in three ways:

- The body always goes on a line of its own, also after a short guard, with the flag off as well.
  Only a Stroustrup list or record body stays behind the arrow, as in a `match` clause.
- A guard that does not fit puts its condition one level in from `with` (two below an indent of 4,
  see below). After a multiline pattern that is the column of the closer, where a `match` clause has
  it two columns past the closer with an indent of 4. The arrow stays at the end of the condition
  instead of going on a line of its own.
- `fsharp_align_function_signature_to_indentation` does not move the arrow here (1.11): the output
  is the same with it on.

```fsharp
try
    body
with SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) when isInfix ->
    handler

try
    body
with SynExpr.Ident ident when
    ident.idText.StartsWith("op_")
    && not (isOperatorWithoutSpace ident.idText) ->
    handler

try
    body
with SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) when
    funcExpr.Range.StartLine <> argExpr.Range.EndLine
    && isInfix ->
    handler
```

With an indent below 4 the condition goes two levels in from `with`: one level gave invalid code at
an indent of 2 (https://github.com/fsprojects/fantomas/issues/2784). ✅ Today, `indent_size = 2`:

```fsharp
try
  body
with SynExpr.App(
      isInfix = true
      funcExpr = funcExpr
      argExpr = argExpr
    ) when
    funcExpr.Range.StartLine <> argExpr.Range.EndLine
    && isInfix ->
  handler
```

What the parser allows after `with` limits the options above. Checked with SDK 11:

- An arrow on a line of its own starts at most one column left of the pattern, the same limit as
  the closer (1.20): with `with` at column W, at W+4 or right of it. That holds after any pattern.
  After a multiline pattern the closer is at W+4 with an indent of 2 or 4, and at W+6 with 3.
- With an indent of 4 or more the body is at W+4 or right of it, so the arrow on the column of the
  body, as a `match` clause has it today and in options A and C, parses. With an indent below 4 it
  does not (W+2, W+3), and the first column on the indent grid where it does is the column of the
  condition, which after a multiline pattern is also the column of the closer.
- `when` on a line of its own, on the column of the closer or one level past it, parses, with the
  arrow on the column of `when`, as option C has it, or on the column of the closer.
- The arrow back on the column of `with` does not parse, so option B can take it back no further
  than W+4, the column of the closer with an indent of 2 or 4:

```fsharp
try
    body
with SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    ) when
    funcExpr.Range.StartLine <> argExpr.Range.EndLine
    && isInfix
-> // <- on the column of `with`
    handler
```

```
error FS0010: Incomplete structured construct at or before this point in pattern matching.
Expected '->' or other token.
```

With an indent of 2, the arrow on the column of the body does not parse either:

```fsharp
try
  body
with SynExpr.App(
      isInfix = true
      funcExpr = funcExpr
      argExpr = argExpr
    ) when
    funcExpr.Range.StartLine <> argExpr.Range.EndLine
    && isInfix
  -> // <- on the column of the body, W+2
  handler
```

```
error FS0010: Incomplete structured construct at or before this point in pattern matching.
Expected '->' or other token.
```

### 2.16 A Stroustrup list or record after `as` inside another pattern

At the top of a clause the bracket stays beside `as` (1.26). In a single parenthesized
argument the brace of a record also stays beside `as` (1.27). A list there and both
forms in other nested positions still follow the usual rule for `as` (1.19).

🟦 Stroustrup:

```fsharp
match e with
| Some(SynExpr.Ident someLongIdentifierName as [ firstLongIdentifier
                                                 secondLongIdentifier
                                                 third ]) ->
    body
| _ -> ()
```

✅ Today, Stroustrup:

```fsharp
match e with
| Some(
    SynExpr.Ident someLongIdentifierName as
        [ firstLongIdentifier; secondLongIdentifier; third ]
  ) ->
    body
| _ -> ()
```

Option, the bracket stays beside `as`, as after `Some`. It parses:

```fsharp
match e with
| Some(
    SynExpr.Ident someLongIdentifierName as [
        firstLongIdentifier
        secondLongIdentifier
        third
    ]
  ) ->
    body
| _ -> ()
```

## 3. Edge cases the old code handles

`genClauseLegacy` handles situations that we have not discussed for the flag yet. With the flag on,
a clause in one of these situations is handed to `genClauseLegacy` as a whole, so it keeps its old
layout (only its pattern is new). Each one needs a decision before the flag can lay it out.

### 3.1 Trivia before the arrow (#2888)

Left to the old clause layout.

Comments between the pattern and the arrow put the arrow on a line of its own. The old code writes
a space before it, so it does not land on the column of the bar.

🟦

```fsharp
match subcategory with
| BuildPhaseSubcategory.Internal
// Getting here means the compiler has ICE-d.
// Just treat as an unknown-to-LanguageService error.
 -> false
```

✅ Flag on, today: the same.

❌ Without the space, the arrow lands on the column of the bar, which ends the clause. Fantomas then
reports that it cannot format the file:

```fsharp
match subcategory with
| BuildPhaseSubcategory.Internal
// Getting here means the compiler has ICE-d.
// Just treat as an unknown-to-LanguageService error.
-> false
```

### 3.2 `fsharp_experimental_keep_indent_in_branch`

Left to the old clause layout. Our own code uses this setting.

With this setting, the body of the last clause stays on the indentation of the bar, after an empty
line, when it does not fit behind the arrow.

🟦 With the setting on:

```fsharp
let f x =
    match x with
    | None -> ()
    | Some x ->

    let y = x + 1
    printfn "%d" y
    y
```

✅ Flag on, today: the same. Without the setting, the body is indented as in any other clause:

```fsharp
let f x =
    match x with
    | None -> ()
    | Some x ->
        let y = x + 1
        printfn "%d" y
        y
```

### 3.3 A Stroustrup body keeps its closer off the bar (#2990)

Left to the old clause layout, as is every Stroustrup body (2.2). The old code takes an absolute
column for it.

A body that opens behind the arrow, `-> {`, closes its bracket back on the column its line starts
on, which is the column of the bar. There the bar of the next clause no longer parses. So the column
after `| ` is taken as the start column, and the closer lands under the pattern.

🟦 and ✅, Stroustrup:

```fsharp
match x with
| A -> {
    Name = funcExpression
    Argument = argumentExpression
    Range = range
  }
| _ -> ()
```

❌ The closer on the column of the bar:

```fsharp
match x with
| A -> {
    Name = funcExpression
    Argument = argumentExpression
}
| _ -> ()
```

```
error FS0010: Unexpected symbol '|' in implementation file
```

### 3.4 A comment before an item after the bar

Not handled by the flag. With the flag on, the output does not parse.

At the top of a clause the flag puts an item two columns right of the bar by writing two spaces
(`sepTwoSpaces`) after a newline, not by raising the indentation. A comment on a line of its own
before the item ends with a newline, and that newline goes back to the indentation, which is the
column of the bar. The item lands there and ends the clause. The old code wraps the pattern in
`atCurrentColumn`, so its indentation is the column after `| `.

It is reproduced for an item of a `::` chain and an item of a tuple. Everywhere the flag writes
`sepTwoSpaces` after a newline, a comment before the next node can do the same. Closing brackets do not:
`genPatClosingBracketInClause` writes them, and it sets the column their line starts at instead.

An `as` has it too, when the comment before it belongs to the whole pattern on its left:

```fsharp
match e with
| Some a
  // under
  as x -> body
| _ -> ()
```

❌ Flag on, today, with the same error as below:

```fsharp
match e with
| Some a
// under
as x -> body
| _ -> ()
```

A comment that belongs to the closing bracket on its left is fine (3.5).

🟦

```fsharp
match e with
| a ::
  // before b
  b :: rest -> body
| _ -> ()

match e with
| a,
  // before b
  b -> body
| _ -> ()
```

❌ Flag on, today. The `::` before the comment also stays alone on its line:

```fsharp
match e with
| a
  ::
// before b
b
  :: rest ->
    body
| _ -> ()

match e with
| a,
  // before b
b ->
    body
| _ -> ()
```

```
error FS0010: Incomplete structured construct at or before this point in pattern matching.
Expected '->' or other token.
```

### 3.5 Trivia before a closer at the top of a clause

Handled for every closer, `)`, `]` and `}`, with every bracket style: a comment left of the items, a blank
line or a directive above the closer leaves it where the pattern starts.

✅

```fsharp
match e with
| (
    SynExpr.App(
        isInfix = true
        funcExpr = funcExpr
        argExpr = argExpr
    )
  // before closer
  ) ->
    body
| {
    FieldName = fieldName
    Expr = Some fieldExpression

  } ->
    body
| _ -> ()
```

Two things are left:

- An argument that is there with only some of the defines. Without them it is `Some()`, which the old code
  lays out, and its `)` still goes on the column of the bar. With the flag on, the output of this does
  not parse:

  ```fsharp
  match e with
  | Some(
  #if DEBUG
      first
  #endif
      ) -> body
  | _ -> ()
  ```

- A comment on a line of its own between the closer and the `->` needs a second pass to settle, as it does
  with the flag off.

### 3.6 A multiline pattern before `&` at the top of a clause

Not handled by the flag. With the flag on, the output does not parse.

The pattern before the first `&` is laid out as if it were inside another pattern, so its closer goes
back to the start of its line, which is the column of the bar. That holds for every pattern with a
closer: `Case(`, `Some [` and `Some {`. After the `&` there is no problem.

🟦

```fsharp
match e with
| ParseArguments(firstArgumentPattern, secondArgumentPattern)
    & Other -> body
| _ -> ()
```

❌ Flag on, today:

```fsharp
match e with
| ParseArguments(
    firstArgumentPattern,
    secondArgumentPattern
) // <- on the column of the bar, which ends the clause
    & Other ->
    body
| _ -> ()
```

```
error FS0010: Incomplete structured construct at or before this point in pattern matching.
Expected '->' or other token.
```

### 3.7 A comment under a closer that stands left of its opener

Not handled by the flag. With the flag on, the output needs a second pass to settle, with every bracket
style that puts the items on lines of their own.

In the source below `]` stands left of its `[`, so the comment under it belongs to the `]` token. That
makes the list too long for one line, although it fits:

```fsharp
match e with
| Some([
    first
  ]
  (* list *)
  ) -> body
| _ -> ()
```

✅ Flag on, first pass:

```fsharp
match e with
| Some(
    [
        first
    ]
    (* list *)
  ) ->
    body
| _ -> ()
```

✅ Flag on, second pass. The comment now belongs to the list as a whole, so the list goes on one line:

```fsharp
match e with
| Some(
    [ first ]
    (* list *)
  ) ->
    body
| _ -> ()
```

### 3.8 A comment under an opening bracket with an indent of 2

Handled by the flag. At the top of a clause, with `indent_size = 2`, both indent levels go before
the trivia on the opening bracket. Otherwise the first item starts one level to the left of the
others. In a record that can end the pattern. In a list the second item can become an argument
of the first, so that a pattern for two items matches one instead.

The first item is measured from the same column as the others. Measuring it from the
column before the indent can leave it too wide until the second pass.

Stroustrup, `indent_size = 2`:

```fsharp
match e with
| Some
    {
    // c
        FieldName = fieldName
        Range = range
    } -> body
| _ -> ()
```

✅

```fsharp
match e with
| Some {
    // c
    FieldName = fieldName
    Range = range
  } ->
  body
| _ -> ()
```

## 4. To do for expressions, once patterns are settled

Where the flag goes further than the expression does, and the expression should probably follow. None of
this is part of the flag. Add to it whenever a decision in section 1 deviates by choice and the
expression should follow.

### 4.1 A single list or record in parentheses opens on the line of the name, Stroustrup

The pattern does this: `Some([` (1.16) and `Some({` (1.24). The expression only does it without
parentheses, `Some [` and `Some {`.

Expression today, Stroustrup. An anonymous record, `{|`, and a method call, `x.Foo(`, give the same:

```fsharp
let a =
    Some(
        [
            firstLongIdentifier
            secondLongIdentifier
            thirdLongIdentifier
        ]
    )

let b =
    Some(
        {
            FieldName = fieldName
            Expr = Some fieldExpression
            Range = range
        }
    )
```

Option, as the pattern:

```fsharp
let a =
    Some([
        firstLongIdentifier
        secondLongIdentifier
        thirdLongIdentifier
    ])

let b =
    Some({
        FieldName = fieldName
        Expr = Some fieldExpression
        Range = range
    })
```
