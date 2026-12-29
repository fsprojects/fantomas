---
category: End-users
categoryindex: 1
index: 1000
---
# FAQ

## Why the name "Fantomas"?

There are a few reasons to choose the name as such.
First, it starts with an "F" just like many other F# projects.
Second, Fantomas is my favourite character in the literature.
Finally, Fantomas has the same Greek root as "[phantom](https://en.wiktionary.org/wiki/phantom)"; coincidentally F# ASTs and formatting rules are so *mysterious* to be handled correctly.

## What is `fantomas-tool`?

That is the previous name of the dotnet tool. `v4.7.9` was the last stable release under that name.  
Please use [fantomas](https://www.nuget.org/packages/fantomas/) instead and remove all traces of `fantomas-tool` in your `dotnet-tools.json` file.

## Why exit code 99 for a failed format check?

No real reason, it was [suggested](https://github.com/fsprojects/fantomas/pull/655#discussion_r374849907) by the contributor [lpedrosa](https://github.com/lpedrosa).  
It also reminds us of a certain Jay-Z song 😉.

## Can I make a style suggestion?

As mention in [style guide](https://fsprojects.github.io/fantomas/docs/end-users/StyleGuide.html), Fantomas adheres to [Microsoft](https://docs.microsoft.com/en-us/dotnet/fsharp/style-guide/formatting) and [G-Research](https://github.com/G-Research/fsharp-formatting-conventions) style guidelines.  
For any style related suggestion, please head over to [fsharp/fslang-design](https://github.com/fsharp/fslang-design#style-guide).  
[More context](https://fsprojects.github.io/fantomas/docs/end-users/StyleGuide.html#Why-style-changes-are-rare).

## Is it safe to use the Alpha version of Fantomas?

Preview alpha versions are generally safe to use but there is no guarantee that the style wouldn't change due to ongoing development.  
You should check the [changelog](https://github.com/fsprojects/fantomas/blob/main/CHANGELOG.md) to see if there's any relevant change to try out in the Alpha.

## Why does Fantomas format my lists strangely when I pass them as arguments?

Prior to the new [indexing syntax](https://devblogs.microsoft.com/dotnet/whats-new-in-fsharp-6/#making-f-simpler-to-learn-indexing-with-expridx), introduced in F# 6.0, you could write code like
```fsharp
Radio.Input.Props[Checked false
                  OnChange(fun _ -> settings |> updateSettings)]
```
without the compiler nagging you about the missing space between the callee (`Props`) and the argument (`[Checked false ...]`). See issue [2754](https://github.com/fsprojects/fantomas/issues/2754) for another example.  
Since F# 6.0, Fantomas interprets the list as an index expression and formats it accordingly.  
In such a case, just add a space between the callee and the list and you should be good to go.

## Why doesn't my formatted code compile with an older .NET SDK?

Fantomas uses a recent F# parser, so its output can contain layouts that older compilers don't accept.
When the parser starts to accept a new layout, we usually wait a few versions before Fantomas uses it. There is no fixed rule for how long, so a much older SDK can still run into this.

The best fix is to update your SDK. If you can't, use an older version of Fantomas, or change the code so the layout isn't needed.
For example, if a long `match` expression is the problem, give it a name with `let` first. See issue [2791](https://github.com/fsprojects/fantomas/issues/2791).

<fantomas-nav source="{{fsdocs-source-filename}}" previous="{{fsdocs-previous-page-link}}"></fantomas-nav>
