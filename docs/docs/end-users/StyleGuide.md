---
category: End-users
categoryindex: 1
index: 13
---
# Style guide

Fantomas tries to adhere to two F# style guides:

- [Microsoft](https://docs.microsoft.com/en-us/dotnet/fsharp/style-guide/formatting)
- [G-Research](https://github.com/G-Research/fsharp-formatting-conventions)

By default Fantomas  will format the code according to the Microsoft guide.   
The benefit of these guides is that this allows us, as the F# community, to write code in the same manner.  

## How Fantomas formats code

Fantomas rewrites the entire source text after formatting rather than adjusting it in place, which
means the output has to mean what the input meant. That constraint is behind a handful of behaviors
that can be surprising at first but are deliberate. See [Design decisions](./DesignDecisions.html).

## Let it go

If you are not used to having a code formatter, you might struggle a bit at first. A part of using a code formatter is about letting go how you wrote things and accept a common consistent style instead.  
When embraced, this can truly be **a liberation feeling**. You can play _jazz_ while typing the code, focus on the task at hand and have the same output as if anyone in your team would have written it.

## A cautionary tale

The responsibility of the coding style is also a shared one. The maintainers of Fantomas do not dictate how things should look like.  
Instead, conversations are held over at [fsharp/fslang-design](https://github.com/fsharp/fslang-design#style-guide).  

Over the years, a lot of consumers of Fantomas have requested numerous features. These often go against the philosophy of being consistent amongst the community.
If there were a _gazillion of settings_ to please everybody it would be a _missed opportunity_ to see all F# code bases in the same style.  

And more importantly the maintenance cost of each setting is always carried by only a handful of people. **The hardship of having a setting is so high that in almost all cases it is not worth having it**.  
Even when someone proposes to contribute the setting, it always leads to lament and sorrow for the maintainers to carry. 

## Why style changes are rare

We know the default style isn't perfect for everyone. That is a trade-off: one style for the whole community is worth more than a style that suits each of us.

F# also wasn't designed with a code formatter in mind. Some layouts that look nice don't parse, or only work in some places.
So Fantomas does its best to be consistent, even where the result isn't the prettiest.

Everybody reads code, so everybody has an idea of how it should look. The hard part is turning that idea into rules a machine can follow.

Usually we get one code example and a reason why it should look different. That is a start, but it isn't the whole story.
Fantomas works on the syntax tree, where the same idea shows up in several shapes. Say you want to change how records look:

```fsharp
// a record type
type Point = { X: int; Y: int }

// a record expression
let p = { X = 1; Y = 2 }

// a record pattern
let { X = x; Y = y } = p
```

All three are records, but each has its own rules. Does your idea work for all of them?

Before you propose a change, ask yourself:

- What happens when the code doesn't fit on one line?
- What happens when it sits inside other code, such as a function argument or a `match`?
- What happens when there is a comment in the middle?
- Does it still parse everywhere?
- Is it worth changing everyone's code for?

Most proposals stop because nobody worked through these questions. If you do, you have a real chance.
Make your case at [fsharp/fslang-design](https://github.com/fsharp/fslang-design#style-guide), not in the Fantomas repository. Once it is agreed there, it needs to be:

- Documented in the style guide (over at [dotnet/docs](https://github.com/dotnet/docs/blob/main/docs/fsharp/style-guide/formatting.md))
- Implemented in Fantomas

If your team really needs something else, you can also maintain your own version of Fantomas. That's fine, it's open source.

## G-Research Style

[G-Research](https://www.gresearch.co.uk/) has been our _single enterprise sponsor_ for the last five years. **Fantomas would not exist** in it's current form if it were **not for their support**.  
Their interest was to have a tool that automatically format code according to their _internal guidelines_. These have been made available publicly and can be turned on via [various settings](https://github.com/G-Research/fsharp-formatting-conventions/blob/master/.editorconfig).

## Recommendations

To strengthen the message of unity we advise that you do not change the default settings.
The **out-of-the-box experience** should be a result of what the **brightest minds of the community** came up with.
If you are _new_ to the F# language, this is what you want.

<fantomas-nav source="{{fsdocs-source-filename}}" previous="{{fsdocs-previous-page-link}}" next="{{fsdocs-next-page-link}}"></fantomas-nav>
