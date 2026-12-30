---
category: Contributors
categoryindex: 2
index: 12
---
# Trying one line first

Most code in `CodePrinter.fs` has two layouts: a short one, on one line, and a long one, over several lines.
Whether the short one fits depends on everything around it, so a printer cannot know that up front.
It finds out by writing the short version, and undoing it when it goes too far.

Such a try is a **one-line attempt**. Attempts sit inside each other: a binding tries to fit on one line, the call in it
does too, and so does every argument of that call.

While an attempt is going on, the mode of the context is `ShortExpression`, with the last column the line may reach. When a new
line starts, or something follows on a line that is past that column already, the mode becomes `ConfirmedMultiline`, and the rest of
the short version is skipped. When nothing follows, the attempt sees at its end that the line is too long.

The two examples below play that step by step. Every printer has a color, which is the same in the input, in its code,
in the context and in the result.

<script type="module" src="{{root}}content/one-line-attempts.js"></script>

## A call that does not fit

This line is 53 characters long, and the page is 40 wide:

```fsharp
let total = compute (first + second) (third + fourth)
```

It could break after the `=`, in the call, or in one of the sums. No printer looks at the whole line to choose.
Each tries its own short version first, and Fantomas ends up here:

```fsharp
let total =
    compute
        (first + second)
        (third + fourth)
```

**What to watch for:** `third` is one word too many for the call, and for the binding around it as well: neither may go past
column 40. So the call does not even start its long version. The binding goes back, moves the call to a new line, and there the
call gets a second chance.

<one-line-attempts example="nested">
<p>The animation needs JavaScript and a wide screen. In short, this is what it shows:</p>
<ol>
<li>The binding tries one line. Inside it the call tries one line, up to column 40, and inside the call both sums do.</li>
<li><code>third</code> ends at column 43. That is too far for the call, and for the binding around it too, so both attempts are over.</li>
<li>The binding rolls back, and puts the call below <code>let total =</code>.</li>
<li>There the call tries one line again, and ends at column 44. It rolls back, and puts each argument on its own line.</li>
</ol>
</one-line-attempts>

On a wide screen you can drag `max_line_length`, to see the same code fit or break in another place.

## A record that is too wide

Above, the attempt that failed took the one around it along. That is not always so. This line fits on the page with room to
spare, but the record in it is 43 characters wide, and a record may only be 40:

```fsharp
let user = create { Name = "a rather long name for someone" }
```

So the record has to use its long version, which puts every field on a line of its own. With cramped brackets and a single
field, that still is one line, and Fantomas leaves the code as it is.

**What to watch for:** the limit of the record, column 58, is stricter than the 84 of the binding around it. Its attempt
fails on its own, and the binding goes on as if nothing happened.

<one-line-attempts example="stricter">
<p>The animation needs JavaScript and a wide screen. In short, this is what it shows:</p>
<ol>
<li>The binding tries one line, up to column 84. The call in it has no stricter limit, so it only prints its short version.</li>
<li>The record tries one line, up to column 58. It gets past that, so it rolls back to where it started.</li>
<li>Its long version is one line as well, and ends at column 61. That is within the 84 of the binding, so the binding fits.</li>
</ol>
</one-line-attempts>

## The rules behind it

Both examples follow the same rules. They are in `shortExpressionWithFallback` in `Context.fs`, which every attempt goes through.

### How far an attempt may go

`expressionFitsOnRestOfLine` lets an attempt use the rest of the line, up to `max_line_length`. `isShortExpression` gives it a
number of columns, counted from where the line is at that moment:

```fsharp
let lastColumn = ctx.Column + maxWidth
```

So what a printer writes before the attempt does not count, and what it writes inside does. That is why `genBinding` writes `let`
first, and has the left-hand side in both `short` and `long`: `fsharp_max_value_binding_width` counts the name and the
right-hand side, but not the keyword. With a width of 20, only the first of these is too wide:

```fsharp
let aLongName = // <- `aLongName = 1 + 2 + 3` is 21 wide
    1 + 2 + 3

let n = 1 + 2 + 3
```

### When an attempt starts

| The attempt around it | What is printed |
|---|---|
| Is over already | Nothing |
| Has the same limit, or a stricter one | Only the short version, under the limit that is there |
| Has a looser limit, or there is none | The short version, under a limit of its own |

In the second case there is no need for a long version. Take `third + fourth` in the first example: on its own it may go up to column
118, but the call around it stops at 40. When the sum does not fit, neither does the call, and that one goes back.

### After the short version

Only an attempt with a limit of its own has something to decide here:

| The short version | What happens |
|---|---|
| Fits | It stays, and the attempt around it goes on. |
| Is too long, for the attempt around it as well | Nothing more is printed, and the attempt around it goes back. This is the call in the first example. |
| Is too long, but the attempt around it may still fit | It goes back, and prints its long version. This is the record in the second example. |

These rules skip a long version whenever the short one is too long for the attempt around it. That is only right as long as a long
version is never the shorter of the two, so keep that in mind when you write one.

<fantomas-nav source="{{fsdocs-source-filename}}" previous="{{fsdocs-previous-page-link}}" next="{{fsdocs-next-page-link}}"></fantomas-nav>
