---
category: Contributors
categoryindex: 2
index: 10
---
# Printing

This page zooms in on the stage of [the formatting pipeline](./The%20Formatting%20Pipeline.html) that
prints an Oak, trivia and all, as code. `CodePrinter.genFile` walks the Oak and collects `WriterEvent`s
in a `Context`, and `Context.dump` turns those events into the code.

```mermaid
flowchart TD
    RICH["Oak with trivia"]:::near -- "genFile" --> CTX["Context<br/>with its writer events"]
    CTX -- "dump" --> CODE["code"]
    CODE -. "merge" .-> ONE["merged code"]:::near
    classDef near fill:#e8f3f9,stroke:#5aacd6,color:#1d3b4f
```

## WriterEvents and WriterModel

In previous versions of Fantomas, `Context` had a [TextWriter](https://docs.microsoft.com/en-us/dotnet/api/system.io.textwriter?view=net-6.0) that was used to write the output.
This is a more advanced version of a `StringBuilder` and we wrote the formatted code directly to the buffer.

The key problem with this approach was that we couldn't easily revert code that was written to the buffer.  
For example, if the formatted code was crossing the `max_line_length`, we couldn't easily revert the code and try an alternative.

That is why we first capture a collection of `WriterEvent`s in a mutable doubly-linked list (`EventList`) and then reconstruct the formatted code.  
If the code is too long, we roll back to a saved backup point and try an alternative. [Trying one line first](./One-Line%20Attempts.html) shows that step by step, and [EventList Architecture](./EventList%20Architecture.html) has the details.

### WriterModel

When we capture new events we also want to track the current state of the formatting.  
This happens in the `WriterModel` record. It tracks lightweight metadata — line count, column position, indentation level — without building strings.  
By doing this, we can check whether the output exceeds the page width or is multiline, and decide on layout.

When solving a bug, you typically need to change the collected series of events by using a different helper function inside `CodePrinter`.

### CodePrinter

In `CodePrinter` the Oak is traversed, one function per kind of node, each matching on the shape of the
node it is handed.

`CodePrinter` exposes one function, `genFile`.

```fsharp
val genFile: oak: Oak -> (Context -> Context)
```

This takes an `Oak` and it returns a function that takes a `Context` and returns a new `Context`.

We will eventually call this function with an initial `Context`, which holds the configuration being formatted with.
In this function, all events are captured and stored in the `WriterEvents` and `WriterModel`.

While we are traversing the syntax tree, we will compose the `Context -> Context` function based on the content.
`Context.dump` then eventually takes the `Context` and returns the formatted code, and where the cursor ended up.

This may seem a bit complicated, but you typically can see this as an implementation detail and can abstract this when working in `CodePrinter`.

### Creating WriterEvents

There are various helper functions in `CodePrinter` that create `WriterEvent`s.  
In `CodePrinter` we will typically never construct a `WriterEvent` directly.

Instead we can use various helper functions that take the `Context` as parameter and return an updated `Context` with additional events.  
Please take a moment to debug the unit tests in [CodePrinterHelperFunctionsTests.fs](https://github.com/fsprojects/fantomas/blob/main/src/Fantomas.Core.Tests/CodePrinterHelperFunctionsTests.fs).  
This will give you a better understanding of how we capture events in `CodePrinter`.

### Debugging CodePrinter

One thing that is a bit harder to grasp initially, is what is happening when you put a breakpoint in `CodePrinter.fs`.  
In `CodePrinter.fs` we compose a format function that takes a `Context` and returns a `Context`.
We do this by traversing the syntax tree, and when you put a breakpoint in `genTypeDefn` for example:

<!-- TODO: update screenshot -->

![Breakpoint in genTypeDefn](../../images/debugging-code-printer-1.png)

we are still in the process of composing the format function.  
**The Context has not been going through our format function yet!**

If we want to debug when the `Context` is traveling through the format function, we can easily, temporarily, insert an additional function to inspect the `Context` content:

![Breakpoint in Context -> Context](../../images/debugging-code-printer-2.png)

You can use the writer events script to inspect the event stream: `dotnet fsi scripts/writer-events.fsx <file>`.  
The Oak script shows the tree with trivia markers: `dotnet fsi scripts/oak.fsx <file>`.


<fantomas-nav source="{{fsdocs-source-filename}}" previous="{{fsdocs-previous-page-link}}" next="{{fsdocs-next-page-link}}"></fantomas-nav>
