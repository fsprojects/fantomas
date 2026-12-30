---
category: End-users
categoryindex: 1
index: 2
---

<link rel="stylesheet" type="text/css" href="../../content/configuration.css" />
# Configuration

Fantomas ships with a limited series of options.
These can be stored in an [.editorconfig](https://editorconfig.org/) file and will be picked up automatically by the
commandline.  
Your IDE should respect your settings, however the implementation of that is editor specific. Setting the configuration via
UI might be available depending on the IDE.

```
version: 8.1.8+964cfab984a7109ff0a686c9866f2b988e45cf12
```

## Usage

Inside .editorconfig you can specify the file extension and code location to be use per config:

```fsharp
[*.fs]
fsharp_space_before_uppercase_invocation = true

#\ Write a comment by starting the line with a '#'
[*.{fs,fsx,fsi}]
fsharp_bar_before_discriminated_union_declaration = true

#\ Apply specific settings for a targeted subfolder
[src/Elmish/View.fs]
fsharp_multiline_bracket_style = stroustrup

```

## Trying your settings via the online tool

You can quickly try your settings via the <a href="https://fsprojects.github.io/fantomas-tools/#/fantomas/preview" target="_blank">online tool</a>.

<img src="../../online_tool_usage.gif" alt="drawing" width="100%"/>
## Settings recommendations

Fantomas ships with a series of settings that you can use freely depending  on your case.  
However, there are settings that we do not recommend and generally should not be used.
<p><fantomas-setting green></fantomas-setting><strong>Safe to change:</strong> Settings that aren't attached to any guidelines. Depending on your team or your own preferences, feel free to change these as it's been agreed on the codebase, however, you can always use it's defaults.</p>
<p><fantomas-setting orange></fantomas-setting><strong>Use with caution:</strong> Settings where it is not recommended to change the default value. They might lead to incomplete results.</p>
<p><fantomas-setting red></fantomas-setting><strong>Do not use:</strong> Settings that don't follow any guidelines.</p>
<p><fantomas-setting gr="gr"></fantomas-setting><strong>G-Research:</strong> G-Research styling guide. If you use one of these, for consistency reasons you should use all of them.</p>
<p><copy-to-clipboard></copy-to-clipboard><strong>Copy button:</strong> This copies the `.editorconfig` setting text you need to change the default. ⚠️ The copied text will not contain the default value.

## Auxiliary settings

<fantomas-setting orange></fantomas-setting>
### indent_size

<copy-to-clipboard text="indent_size = 2"></copy-to-clipboard>
`indent_size` has to be between 1 and 10.

This preference sets the indentation
The common values are 2 and 4.  
The same indentation is ensured to be consistent in a source file.

```
# Default
indent_size = 4
```

```fsharp
formatCode
    """ 
    let inline selectRandom (f: _ []) =
      let r = random 1.0

      let rec find =
          function
          | 0 -> fst f.[0]
          | n when r < snd f.[n] -> fst f.[n]
          | n -> find (n - 1)

      find <| f.Length - 1
    """
    """
indent_size = 2
    """
```

```
let inline selectRandom (f: _[]) =
  let r = random 1.0

  let rec find =
    function
    | 0 -> fst f.[0]
    | n when r < snd f.[n] -> fst f.[n]
    | n -> find (n - 1)

  find <| f.Length - 1
```

<fantomas-setting green></fantomas-setting>
### max_line_length

<copy-to-clipboard text="max_line_length = 100"></copy-to-clipboard>
`max_line_length` has to be an integer greater or equal to 60.  
This preference sets the column where we break F# constructs into new lines.

```
# Default
max_line_length = 120
```

```fsharp
formatCode
    """ 
    match myValue with
    | Some foo -> someLongFunctionNameThatWillTakeFooAndReturnsUnit foo
    | None -> printfn "nothing"
    """
    """
max_line_length = 60
    """
```

```
match myValue with
| Some foo ->
    someLongFunctionNameThatWillTakeFooAndReturnsUnit foo
| None -> printfn "nothing"
```

<fantomas-setting green></fantomas-setting>
### end_of_line

<copy-to-clipboard text="end_of_line = lf"></copy-to-clipboard>
`end_of_line` determines the newline character, `lf` will add `\n` where `crlf` will add `\r\n`.  
`cr` is not supported by the F# language spec.  
If not set by the user, the default value is determined by `System.Environment.NewLine`.

<fantomas-setting orange></fantomas-setting>
### insert_final_newline

<copy-to-clipboard text="insert_final_newline = false"></copy-to-clipboard>
Adds a final newline character at the end of the file.  
<a href="https://stackoverflow.com/questions/729692/why-should-text-files-end-with-a-newline" target="_blank">Why should text files end with a newline?</a>

```
# Default
insert_final_newline = true
```

```fsharp
formatCode
    """ 
    let a = 42
    """
    """
insert_final_newline = false
    """
```

```
let a = 42
```

## Spacing before parentheses

Fantomas once had a single setting for the space before a parenthesis.
It was [split up](https://github.com/fsprojects/fantomas/pull/649) so that the G-Research style, which uses a space in more places, could be supported.

By default, `foo (x)` gets a space, while `x.ToString()` does not, because that is how .NET methods are usually written and it reads better in fluent code.

The two invocation settings only apply to a plain dotted name. In a longer chain such as `a.Foo(x).Bar(y)`, there is never a space.

<fantomas-setting orange></fantomas-setting>
### fsharp_space_before_parameter

<copy-to-clipboard text="fsharp_space_before_parameter = false"></copy-to-clipboard>
Add a space after the name of a function and before the opening parenthesis of the first parameter.  
This setting influences function definitions.

```
# Default
fsharp_space_before_parameter = true
```

```fsharp
formatCode
    """ 
   let value (a: int) = x
   let DumpTrace() = ()
    """
    """
fsharp_space_before_parameter = false
    """
```

```
let value(a: int) = x
let DumpTrace() = ()
```

<fantomas-setting orange></fantomas-setting>
### fsharp_space_before_lowercase_invocation

<copy-to-clipboard text="fsharp_space_before_lowercase_invocation = false"></copy-to-clipboard>
Add a space after the name of a lowercased function and before the opening parenthesis of the first argument.
This setting influences function invocation in expressions and patterns.
Only the name immediately in front of the parenthesis decides whether this setting or `fsharp_space_before_uppercase_invocation` applies, so `a.B.foo (x)` follows this one and `a.b.Foo(x)` follows the other.
Neither applies unless the whole thing being called is a plain dotted name: a call, an index, a receiver that is not a name, or a type application anywhere in it keeps the parenthesis tight, which leaves `xs.map(f).filter(g)` and `unbox<int>(obj)` untouched by either setting.
See [Formatting chain expressions](./Chains.html#The-two-space-settings).

```
# Default
fsharp_space_before_lowercase_invocation = true
```

```fsharp
formatCode
    """ 
value (a, b)
startTimer ()

match x with
| value (a, b) -> ()
    """
    """
fsharp_space_before_lowercase_invocation = false
    """
```

```
value(a, b)
startTimer()

match x with
| value(a, b) -> ()
```

<fantomas-setting green gr></fantomas-setting>
### fsharp_space_before_uppercase_invocation

<copy-to-clipboard text="fsharp_space_before_uppercase_invocation = true"></copy-to-clipboard>
Add a space after the name of a uppercase function and before the opening parenthesis of the first argument.
This setting influences function invocation in expressions and patterns.
Only the name immediately in front of the parenthesis decides whether this setting or `fsharp_space_before_lowercase_invocation` applies, so `a.b.Foo (x)` follows this one and `a.B.foo(x)` follows the other.
Neither applies unless the whole thing being called is a plain dotted name: a call, an index, a receiver that is not a name, or a type application anywhere in it keeps the parenthesis tight, which leaves `a.Foo(x).Bar(y)` and `X<Y>.Foo(x)` untouched by either setting.
See [Formatting chain expressions](./Chains.html#The-two-space-settings).

```
# Default
fsharp_space_before_uppercase_invocation = false
```

```fsharp
formatCode
    """ 
Value(a, b)
person.ToString()

match x with
| Value(a, b) -> ()
    """
    """
fsharp_space_before_uppercase_invocation = true
    """
```

```
Value (a, b)
person.ToString ()

match x with
| Value (a, b) -> ()
```

<fantomas-setting orange></fantomas-setting>
### fsharp_space_before_class_constructor

<copy-to-clipboard text="fsharp_space_before_class_constructor = true"></copy-to-clipboard>
Add a space after a type name and before the class constructor.

This setting was added together with the other settings for the space before a parenthesis, but it is not part of the G-Research set.

```
# Default
fsharp_space_before_class_constructor = false
```

```fsharp
formatCode
    """ 
    type Person() =
        class
        end
    """
    """
fsharp_space_before_class_constructor = true
    """
```

```
type Person () = class end
```

<fantomas-setting green gr></fantomas-setting>
### fsharp_space_before_member

<copy-to-clipboard text="fsharp_space_before_member = true"></copy-to-clipboard>
Add a space after a member name and before the opening parenthesis of the first parameter.

```
# Default
fsharp_space_before_member = false
```

```fsharp
formatCode
    """ 
    type Person() =
        member this.Walk(distance: int) = ()
        member this.Sleep() = ignore
        member __.singAlong() = ()
        member __.swim(duration: TimeSpan) = ()
    """
    """
fsharp_space_before_member = true
    """
```

```
type Person() =
    member this.Walk (distance: int) = ()
    member this.Sleep () = ignore
    member __.singAlong () = ()
    member __.swim (duration: TimeSpan) = ()
```

## Other spacing

<fantomas-setting green></fantomas-setting>
### fsharp_space_before_colon

<copy-to-clipboard text="fsharp_space_before_colon = true"></copy-to-clipboard>
Add a space before `:`. Please note that not every `:` is controlled by this setting.

This setting has been in Fantomas since its first versions in 2013. It is a matter of taste and is kept for the code bases that rely on it.

```
# Default
fsharp_space_before_colon = false
```

```fsharp
formatCode
    """ 
   type Point = { x: int; y: int }
   let myValue: int = 42
   let update (msg: Msg) (model: Model) : Model = model
    """
    """
fsharp_space_before_colon = true
    """
```

```
type Point = { x : int; y : int }
let myValue : int = 42
let update (msg : Msg) (model : Model) : Model = model
```

<fantomas-setting orange></fantomas-setting>
### fsharp_space_after_comma

<copy-to-clipboard text="fsharp_space_after_comma = false"></copy-to-clipboard>
Adds a space after `,` in tuples.

This setting has been in Fantomas since its first versions in 2013. It is a matter of taste and is kept for the code bases that rely on it.

```
# Default
fsharp_space_after_comma = true
```

```fsharp
formatCode
    """ 
    myValue.SomeFunction(foo, bar, somethingElse)
    (a, b, c)
    """
    """
fsharp_space_after_comma = false
    """
```

```
myValue.SomeFunction(foo,bar,somethingElse)
(a,b,c)
```

<fantomas-setting green gr></fantomas-setting>
### fsharp_space_before_semicolon

<copy-to-clipboard text="fsharp_space_before_semicolon = true"></copy-to-clipboard>
Adds a space before `;` in records, arrays, lists, etc.

```
# Default
fsharp_space_before_semicolon = false
```

```fsharp
formatCode
    """ 
    let a = [ 1 ; 2 ; 3 ]
    let b = [| foo ; bar |]
    type C = { X: int ; Y: int }
    """
    """
fsharp_space_before_semicolon = true
    """
```

```
let a = [ 1 ; 2 ; 3 ]
let b = [| foo ; bar |]
type C = { X: int ; Y: int }
```

<fantomas-setting orange></fantomas-setting>
### fsharp_space_after_semicolon

<copy-to-clipboard text="fsharp_space_after_semicolon = false"></copy-to-clipboard>
Adds a space after `;` in records, arrays, lists, etc.

This setting has been in Fantomas since its first versions in 2013. It is a matter of taste and is kept for the code bases that rely on it.

```
# Default
fsharp_space_after_semicolon = true
```

```fsharp
formatCode
    """ 
    let a = [ 1; 2; 3 ]
    let b = [| foo; bar |]
    type C = { X: int; Y: int }
    """
    """
fsharp_space_after_semicolon = false
    """
```

```
let a = [ 1;2;3 ]
let b = [| foo;bar |]
type C = { X: int;Y: int }
```

<fantomas-setting orange></fantomas-setting>
### fsharp_space_around_delimiter

<copy-to-clipboard text="fsharp_space_around_delimiter = false"></copy-to-clipboard>
Adds a space around delimiters like `[`, `[|`, `{`.

This setting has been in Fantomas since its first versions in 2013. It is a matter of taste and is kept for the code bases that rely on it.

```
# Default
fsharp_space_around_delimiter = true
```

```fsharp
formatCode
    """ 
    let a = [ 1;2;3 ]
    let b = [| 4;5;6 |]
    """
    """
fsharp_space_around_delimiter = false
    """
```

```
let a = [1; 2; 3]
let b = [|4; 5; 6|]
```

## Maximum width constraints

Settings that control the max width of certain expressions.

Fantomas doesn't keep the line breaks you wrote. If it did, two team members could lay out the same code differently, and whoever wrote it first would decide for the whole team.

But code that fits within `max_line_length` isn't always easy to read on one line. These settings decide when to split it, so that no person has to make that call each time.

<fantomas-setting orange></fantomas-setting>
### fsharp_max_if_then_short_width

<copy-to-clipboard text="fsharp_max_if_then_short_width = 15"></copy-to-clipboard>
Control the maximum length for which if/then expression without an else expression can be on one line.  
The [Microsoft F# style guide](https://docs.microsoft.com/en-us/dotnet/fsharp/style-guide/formatting#formatting-if-expressions) recommends to never write such an expression in one line.

> If the else expression is absent, it is recommended to never to write the entire expression in one line.

```
# Default
fsharp_max_if_then_short_width = 0
```

```fsharp
formatCode
    """ 
    if a then 
        ()
    """
    """
fsharp_max_if_then_short_width = 15
    """
```

```
if a then ()
```

<fantomas-setting green></fantomas-setting>
### fsharp_max_if_then_else_short_width

<copy-to-clipboard text="fsharp_max_if_then_else_short_width = 80"></copy-to-clipboard>
Fantomas by default follows the if/then/else conventions listed in the [Microsoft F# style guide](https://docs.microsoft.com/en-us/dotnet/fsharp/style-guide/formatting#formatting-if-expressions).  
This setting facilitates this by determining the maximum character width where the if/then/else expression stays in one line.

```
# Default
fsharp_max_if_then_else_short_width = 60
```

```fsharp
formatCode
    """ 
    if myCheck then truth else bogus
    """
    """
fsharp_max_if_then_else_short_width = 10
    """
```

```
if myCheck then
    truth
else
    bogus
```

<fantomas-setting green></fantomas-setting>
### fsharp_max_infix_operator_expression

<copy-to-clipboard text="fsharp_max_infix_operator_expression = 100"></copy-to-clipboard>
Control the maximum length for which infix expression can be on one line.

```
# Default
fsharp_max_infix_operator_expression = 80
```

```fsharp
formatCode
    """ 
    let WebApp =
        route "/ping" >=> authorized >=> text "pong"
    """
    """
fsharp_max_infix_operator_expression = 20
    """
```

```
let WebApp =
    route "/ping"
    >=> authorized
    >=> text "pong"
```

<fantomas-setting green></fantomas-setting>
### fsharp_max_record_width

<copy-to-clipboard text="fsharp_max_record_width = 60"></copy-to-clipboard>
Control the maximum width for which records should be in one line.

Requires `fsharp_record_multiline_formatter` to be `character_width` to take effect.

```
# Default
fsharp_max_record_width = 40
```

```fsharp
formatCode
    """ 
    type MyRecord = { X: int; Y: int; Length: int }
    let myInstance = { X = 10; Y = 20; Length = 90 }
    """
    """
fsharp_max_record_width = 20
    """
```

```
type MyRecord =
    {
        X: int
        Y: int
        Length: int
    }

let myInstance =
    {
        X = 10
        Y = 20
        Length = 90
    }
```

<fantomas-setting green></fantomas-setting>
### fsharp_max_record_number_of_items

<copy-to-clipboard text="fsharp_max_record_number_of_items = 2"></copy-to-clipboard>
Control the maximum number of fields for which records should be in one line.

Requires `fsharp_record_multiline_formatter` to be
`number_of_items` to take effect.

```
# Default
fsharp_max_record_number_of_items = 1
```

```fsharp
formatCode
    """ 
    type R = { x: int }

    type S = { x: int; y: string }

    type T = { x: int; y: string; z: float }

    let myRecord = { r = 3 }

    let myRecord' = { r with x = 3 }

    let myRecord'' = { r with x = 3; y = "hello" }

    let myRecord''' = { r with x = 3; y = "hello"; z = 0.0 }
    """
    """
fsharp_record_multiline_formatter = number_of_items
fsharp_max_record_number_of_items = 2
    """
```

```
type R = { x: int }

type S = { x: int; y: string }

type T =
    {
        x: int
        y: string
        z: float
    }

let myRecord = { r = 3 }

let myRecord' = { r with x = 3 }

let myRecord'' = { r with x = 3; y = "hello" }

let myRecord''' =
    { r with
        x = 3
        y = "hello"
        z = 0.0
    }
```

<fantomas-setting green></fantomas-setting>
### fsharp_record_multiline_formatter

<copy-to-clipboard text="fsharp_record_multiline_formatter = number_of_items"></copy-to-clipboard>
Split records expressions/statements into multiple lines based on the given condition.  
`character_width` uses character count of the expression, controlled by `fsharp_max_record_width`.  
`number_of_items` uses the number of fields in the record, controlled by `fsharp_max_record_number_of_items`, so records of the same size look the same, however long their contents are.

Note that in either case, record expressions/statements are still governed by `max_line_length`.

```
# Default
fsharp_record_multiline_formatter = character_width
```

```fsharp
formatCode
    """ 
    type R = { x: int }

    type S = { x: int; y: string }

    let myRecord = { r = 3 }

    let myRecord' = { r with x = 3 }

    let myRecord'' = { r with x = 3; y = "hello" }
    """
    """
fsharp_record_multiline_formatter = number_of_items
    """
```

```
type R = { x: int }

type S =
    {
        x: int
        y: string
    }

let myRecord = { r = 3 }

let myRecord' = { r with x = 3 }

let myRecord'' =
    { r with
        x = 3
        y = "hello"
    }
```

<fantomas-setting green></fantomas-setting>
### fsharp_max_array_or_list_width

<copy-to-clipboard text="fsharp_max_array_or_list_width = 100"></copy-to-clipboard>
Control the maximum width for which lists and arrays can be in one line.

Requires `fsharp_array_or_list_multiline_formatter` to be `character_width` to take effect

```
# Default
fsharp_max_array_or_list_width = 80
```

```fsharp
formatCode
    """ 
    let myArray = [| one; two; three |]
    """
    """
fsharp_max_array_or_list_width = 20
    """
```

```
let myArray =
    [|
        one
        two
        three
    |]
```

<fantomas-setting green></fantomas-setting>
### fsharp_max_array_or_list_number_of_items

<copy-to-clipboard text="fsharp_max_array_or_list_number_of_items = 2"></copy-to-clipboard>
Control the maximum number of elements for which lists and arrays can be in one line.

Requires `fsharp_array_or_list_multiline_formatter` to be `number_of_items` to take effect.

```
# Default
fsharp_max_array_or_list_number_of_items = 1
```

```fsharp
formatCode
    """ 
    let myList = [ one; two ]
    let myArray = [| one; two; three |]
    """
    """
fsharp_array_or_list_multiline_formatter = number_of_items
fsharp_max_array_or_list_number_of_items = 2
    """
```

```
let myList = [ one; two ]

let myArray =
    [|
        one
        two
        three
    |]
```

<fantomas-setting green></fantomas-setting>
### fsharp_array_or_list_multiline_formatter

<copy-to-clipboard text="fsharp_array_or_list_multiline_formatter = number_of_items"></copy-to-clipboard>
Split arrays and lists into multiple lines based on the given condition.  
`character_width` uses character count of the expression, controlled by `fsharp_max_array_or_list_width`.  
`number_of_items` uses the number of elements in the array or list, controlled by `fsharp_max_array_or_list_number_of_items`, so lists of the same size look the same, however long their contents are.

Note that in either case, list expressions are still governed by `max_line_length`.

```
# Default
fsharp_array_or_list_multiline_formatter = character_width
```

```fsharp
formatCode
    """ 
    let myArray = [| one; two; three |]
    """
    """
fsharp_array_or_list_multiline_formatter = number_of_items
    """
```

```
let myArray =
    [|
        one
        two
        three
    |]
```

<fantomas-setting green></fantomas-setting>
### fsharp_max_value_binding_width

<copy-to-clipboard text="fsharp_max_value_binding_width = 100"></copy-to-clipboard>
Control the maximum expression width for which let and member value/property bindings should be in one line.  
The width is that of the pattern for the binding plus the right-hand expression but not the keywords (e.g. "let").

```
# Default
fsharp_max_value_binding_width = 80
```

```fsharp
formatCode
    """ 
    let title = "Great title of project"
    type MyType() =
        member this.HelpText = "Some help text"
    """
    """
fsharp_max_value_binding_width = 10
    """
```

```
let title =
    "Great title of project"

type MyType() =
    member this.HelpText =
        "Some help text"
```

<fantomas-setting green></fantomas-setting>
### fsharp_max_function_binding_width

<copy-to-clipboard text="fsharp_max_function_binding_width = 40"></copy-to-clipboard>
Control the maximum width for which function and member bindings should be in one line.  
In contrast to `fsharp_max_value_binding_width`, only the right-hand side expression of the binding is measured.

```
# Default
fsharp_max_function_binding_width = 40
```

```fsharp
formatCode
    """ 
    let printScore score total = printfn "%i / %i" score total

    type Triangle() =
        member this.CalculateSurface(width: int, height: int) = width * height / 2
    """
    """
fsharp_max_function_binding_width = 10
    """
```

```
let printScore score total =
    printfn "%i / %i" score total

type Triangle() =
    member this.CalculateSurface(width: int, height: int) =
        width * height / 2
```

<fantomas-setting green gr></fantomas-setting>
### fsharp_multiline_bracket_style

<copy-to-clipboard text="fsharp_multiline_bracket_style = stroustrup"></copy-to-clipboard>
* `cramped` is the most compact, and feels familiar if you know OCaml or Haskell. It was the default for years. Fields are harder to move around, and they don't line up with `indent_size`.
* `aligned` is the default. Every field has its own line, so adding, removing or reordering one is easy, and the brackets line up.
* `stroustrup` has the same benefits and saves a line. It is familiar from C-like languages, but it is the hardest of the three for the F# parser.

`aligned` is the default because it works everywhere. With `stroustrup`, some expressions can't have their opening bracket on the line above, because of where they sit in the surrounding code.
Fantomas then falls back to `aligned`, so the result is less consistent. Some of these limits come from the F# parser, and improvements there are welcome.

```
# Default
fsharp_multiline_bracket_style = aligned
```

```fsharp
formatCode
    """ 
    let myRecord =
        { Level = 1
          Progress = "foo"
          Bar = "bar"
          Street = "Bakerstreet"
          Number = 42 }

    type Range =
        { From: float
          To: float
          FileName: string }

    let a =
        [| (1, 2, 3)
           (4, 5, 6)
           (7, 8, 9)
           (10, 11, 12)
           (13, 14, 15)
           (16, 17,18)
           (19, 20, 21) |]
    """
    """
fsharp_multiline_bracket_style = aligned
    """
```

```
let myRecord =
    {
        Level = 1
        Progress = "foo"
        Bar = "bar"
        Street = "Bakerstreet"
        Number = 42
    }

type Range =
    {
        From: float
        To: float
        FileName: string
    }

let a =
    [|
        (1, 2, 3)
        (4, 5, 6)
        (7, 8, 9)
        (10, 11, 12)
        (13, 14, 15)
        (16, 17, 18)
        (19, 20, 21)
    |]
```

```fsharp
formatCode
    """ 
    let myRecord =
        { Level = 1
          Progress = "foo"
          Bar = "bar"
          Street = "Bakerstreet"
          Number = 42 }

    type Range =
        { From: float
          To: float
          FileName: string }

    let a =
        [| (1, 2, 3)
           (4, 5, 6)
           (7, 8, 9)
           (10, 11, 12)
           (13, 14, 15)
           (16, 17,18)
           (19, 20, 21) |]
    """
    """
fsharp_multiline_bracket_style = stroustrup
    """
```

```
let myRecord = {
    Level = 1
    Progress = "foo"
    Bar = "bar"
    Street = "Bakerstreet"
    Number = 42
}

type Range = {
    From: float
    To: float
    FileName: string
}

let a = [|
    (1, 2, 3)
    (4, 5, 6)
    (7, 8, 9)
    (10, 11, 12)
    (13, 14, 15)
    (16, 17, 18)
    (19, 20, 21)
|]
```

<fantomas-setting green></fantomas-setting>
### fsharp_newline_before_multiline_computation_expression

<copy-to-clipboard text="fsharp_newline_before_multiline_computation_expression = false"></copy-to-clipboard>
Insert a newline before a computation expression that spans multiple lines.

By default, the name of a computation expression, such as `task` or `async`, starts on its own line. Set this to `false` to keep it on the same line as the `=`.
It was split from the `stroustrup` style after concerns from the community, see [the discussion](https://github.com/fsprojects/fantomas/issues/2276).

```
# Default
fsharp_newline_before_multiline_computation_expression = true
```

```fsharp
formatCode
    """ 
    let something =
        task {
            let! thing = otherThing ()
            return 5
        }
    """
    """
fsharp_newline_before_multiline_computation_expression = false
    """
```

```
let something = task {
    let! thing = otherThing ()
    return 5
}
```

## G-Research style

A series of settings required to conform with the [G-Research style guide](https://github.com/G-Research/fsharp-formatting-conventions).  
From a consistency point of view, it is recommend to enable all these settings instead of cherry-picking a few.

<fantomas-setting green gr></fantomas-setting>
### fsharp_newline_between_type_definition_and_members

<copy-to-clipboard text="fsharp_newline_between_type_definition_and_members = false"></copy-to-clipboard>
Adds a new line between a type definition and its first member.

```
# Default
fsharp_newline_between_type_definition_and_members = true
```

```fsharp
formatCode
    """ 
type Range =
    { From: float
      To: float }

    member this.Length = this.To - this.From
    """
    """
fsharp_newline_between_type_definition_and_members = false
    """
```

```
type Range =
    {
        From: float
        To: float
    }

    member this.Length = this.To - this.From
```

<fantomas-setting green gr></fantomas-setting>
### fsharp_align_function_signature_to_indentation

<copy-to-clipboard text="fsharp_align_function_signature_to_indentation = true"></copy-to-clipboard>
When a function signature exceeds the `max_line_length`, Fantomas will put all parameters on separate lines.  
This setting also places the equals sign and return type on a new line.

```
# Default
fsharp_align_function_signature_to_indentation = false
```

```fsharp
formatCode
    """ 
[<FunctionName("FormatCode")>]
let run 
    ([<HttpTrigger(AuthorizationLevel.Anonymous, "get", "post", Route = "{*any}")>] req: HttpRequest)
    (log: ILogger)
    : HttpResponse =
    Http.main CodeFormatter.GetVersion format FormatConfig.FormatConfig.Default log req
    """
    """
fsharp_align_function_signature_to_indentation = true
    """
```

```
[<FunctionName("FormatCode")>]
let run
    ([<HttpTrigger(AuthorizationLevel.Anonymous, "get", "post", Route = "{*any}")>] req: HttpRequest)
    (log: ILogger)
    : HttpResponse
    =
    Http.main CodeFormatter.GetVersion format FormatConfig.FormatConfig.Default log req
```

<fantomas-setting green gr></fantomas-setting>
### fsharp_alternative_long_member_definitions

<copy-to-clipboard text="fsharp_alternative_long_member_definitions = true"></copy-to-clipboard>
Provides an alternative way of formatting long member and constructor definitions,
where the difference is mainly in the equal sign and returned type placement.

```
# Default
fsharp_alternative_long_member_definitions = false
```

```fsharp
formatCode
    """ 
type C
    (
        aVeryLongType: AVeryLongTypeThatYouNeedToUse,
        aSecondVeryLongType: AVeryLongTypeThatYouNeedToUse,
        aThirdVeryLongType: AVeryLongTypeThatYouNeedToUse
    ) =
    class
    end

type D() =
    member _.LongMethodWithLotsOfParameters
        (
            aVeryLongParam: AVeryLongTypeThatYouNeedToUse,
            aSecondVeryLongParam: AVeryLongTypeThatYouNeedToUse,
            aThirdVeryLongParam: AVeryLongTypeThatYouNeedToUse
        ) : ReturnType =
        42

type E() =
    new
        (
            aVeryLongType: AVeryLongTypeThatYouNeedToUse,
            aSecondVeryLongType: AVeryLongTypeThatYouNeedToUse,
            aThirdVeryLongType: AVeryLongTypeThatYouNeedToUse
        ) = E()
    """
    """
fsharp_alternative_long_member_definitions = true
    """
```

```
type C
    (
        aVeryLongType: AVeryLongTypeThatYouNeedToUse,
        aSecondVeryLongType: AVeryLongTypeThatYouNeedToUse,
        aThirdVeryLongType: AVeryLongTypeThatYouNeedToUse
    )
    = class end

type D() =
    member _.LongMethodWithLotsOfParameters
        (
            aVeryLongParam: AVeryLongTypeThatYouNeedToUse,
            aSecondVeryLongParam: AVeryLongTypeThatYouNeedToUse,
            aThirdVeryLongParam: AVeryLongTypeThatYouNeedToUse
        )
        : ReturnType
        =
        42

type E() =
    new
        (
            aVeryLongType: AVeryLongTypeThatYouNeedToUse,
            aSecondVeryLongType: AVeryLongTypeThatYouNeedToUse,
            aThirdVeryLongType: AVeryLongTypeThatYouNeedToUse
        )
        =
        E()
```

<fantomas-setting green gr></fantomas-setting>
### fsharp_multi_line_lambda_closing_newline

<copy-to-clipboard text="fsharp_multi_line_lambda_closing_newline = true"></copy-to-clipboard>
Places the closing parenthesis of a multiline lambda argument on the next line.

```
# Default
fsharp_multi_line_lambda_closing_newline = false
```

```fsharp
formatCode
    """ 
let printListWithOffset a list1 =
    List.iter
        (fun { ItemOne = a } ->
            // print
            printfn "%s" a)
        list1

let printListWithOffset a list1 =
    list1
    |> List.iter
        (fun elem ->
            // print stuff
            printfn "%d" (a + elem))
    """
    """
fsharp_multi_line_lambda_closing_newline = true
    """
```

```
let printListWithOffset a list1 =
    List.iter
        (fun { ItemOne = a } ->
            // print
            printfn "%s" a
        )
        list1

let printListWithOffset a list1 =
    list1
    |> List.iter (fun elem ->
        // print stuff
        printfn "%d" (a + elem)
    )
```

<fantomas-setting orange gr></fantomas-setting>
### fsharp_experimental_keep_indent_in_branch

<copy-to-clipboard text="fsharp_experimental_keep_indent_in_branch = true"></copy-to-clipboard>
Breaks the normal indentation flow for the last branch of a pattern match or if/then/else expression.  
Only when the last pattern match or else branch was already at the same level of the entire match or if expression.

*This feature is experimental and is subject to change.*

```
# Default
fsharp_experimental_keep_indent_in_branch = false
```

```fsharp
formatCode
    """ 
let main argv =
    let args = parse argv

    let instructions = Library.foo args

    if args.DryRun = RunMode.Dry then
        printfn "Would execute actions, but --dry-run was supplied: %+A" instructions
        0
    else

    // proceed with main method
    let output = Library.execute instructions
    // do more stuff
    0
    """
    """
fsharp_experimental_keep_indent_in_branch = true
    """
```

```
let main argv =
    let args = parse argv

    let instructions = Library.foo args

    if args.DryRun = RunMode.Dry then
        printfn "Would execute actions, but --dry-run was supplied: %+A" instructions
        0
    else

    // proceed with main method
    let output = Library.execute instructions
    // do more stuff
    0
```

<fantomas-setting green gr></fantomas-setting>
### fsharp_bar_before_discriminated_union_declaration

<copy-to-clipboard text="fsharp_bar_before_discriminated_union_declaration = true"></copy-to-clipboard>
Always use a `|` before every case in the declaration of a discriminated union.  
If `false`, a `|` character is used only in multiple-case discriminated unions, and is omitted in short single-case DUs.

```
# Default
fsharp_bar_before_discriminated_union_declaration = false
```

```fsharp
formatCode
    """ 
    type MyDU = Short of int
    """
    """
fsharp_bar_before_discriminated_union_declaration = true
    """
```

```
type MyDU = | Short of int
```

## Other

Some additional settings that don't fit into any style guide.

<fantomas-setting green></fantomas-setting>
### fsharp_blank_lines_around_nested_multiline_expressions

<copy-to-clipboard text="fsharp_blank_lines_around_nested_multiline_expressions = false"></copy-to-clipboard>
Surround **nested** multi-line expressions with blank lines.  
The blank lines make each part stand out. Inside a function, some people find that they break the flow. Set this to `false` to keep nested code compact.

Existing blank lines are always preserved (via trivia), with exception when [fsharp_keep_max_number_of_blank_lines](#fsharp_keep_max_number_of_blank_lines) is used.  
Top level expressions will always follow the [2020 blank lines revision](../contributors/Formatting%20Conventions.html#2020-Revision) principle.

```
# Default
fsharp_blank_lines_around_nested_multiline_expressions = true
```

```fsharp
formatCode
    """ 
    let topLevelFunction () =
        printfn "Something to print"

        try
                nothing ()
        with
        | ex ->
            splash ()
        ()

    let secondTopLevelFunction () =
        // ...
        ()
    """
    """
fsharp_blank_lines_around_nested_multiline_expressions = false
    """
```

```
let topLevelFunction () =
    printfn "Something to print"

    try
        nothing ()
    with ex ->
        splash ()
    ()

let secondTopLevelFunction () =
    // ...
    ()
```

<fantomas-setting green></fantomas-setting>
### fsharp_keep_max_number_of_blank_lines

<copy-to-clipboard text="fsharp_keep_max_number_of_blank_lines = 1"></copy-to-clipboard>
Set maximal number of consecutive blank lines to keep from original source. It doesn't change number of new blank lines generated by Fantomas.

Blank lines are one of the few things Fantomas keeps from your code, because they can separate groups of related code.
Set a low number, such as `1`, if you want the spacing to be the same whoever wrote the code.

```
# Default
fsharp_keep_max_number_of_blank_lines = 100
```

```fsharp
formatCode
    """ 
    open Foo

    let x = 42
    """
    """
fsharp_keep_max_number_of_blank_lines = 1
    """
```

```
open Foo

let x = 42
```

<fantomas-setting orange></fantomas-setting>
### fsharp_experimental_elmish

<copy-to-clipboard text="fsharp_experimental_elmish = true"></copy-to-clipboard>
Applies the Stroustrup style to the final (two) array or list argument(s) in a function application.  
Note that this behaviour is also active when `fsharp_multiline_bracket_style = stroustrup`.

Use this for HTML-like code, such as Fable.React, Feliz or Giraffe views. It keeps the opening bracket of the child elements on the line of the tag, which avoids deep nesting.
See [the recipes](./Recipes.html#HTML-DSL) for examples.

It works well when you only turn it on for the files that hold your views, so the rest of your code keeps its own style:

```fsharp
[src/Views/**.fs]
fsharp_experimental_elmish = true

```

It is called experimental because we have had little feedback on it, and the layout may still change. If you use it, let us know how it works for you.

```
# Default
fsharp_experimental_elmish = false
```

```fsharp
formatCode
    """ 
let dualList =
    div
        []
        [
            h1 [] [ str "Some title" ]
            ul
                []
                [
                    for p in model.Points do
                        li [] [ str $"%i{p.X}, %i{p.Y}" ]
                ]
            hr []
        ]

let singleList =
    Html.div
        [
            Html.h1 [ str "Some title" ]
            Html.ul
                [
                    for p in model.Points do
                        Html.li [ str $"%i{p.X}, %i{p.Y}" ]
                ]
        ]
    """
    """
fsharp_experimental_elmish = true
    """
```

```
let dualList =
    div [] [
        h1 [] [ str "Some title" ]
        ul [] [
            for p in model.Points do
                li [] [ str $"%i{p.X}, %i{p.Y}" ]
        ]
        hr []
    ]

let singleList =
    Html.div [
        Html.h1 [ str "Some title" ]
        Html.ul [
            for p in model.Points do
                Html.li [ str $"%i{p.X}, %i{p.Y}" ]
        ]
    ]
```

<fantomas-nav source="docs/end-users/Configuration.fsx" previous="GettingStarted.md" next="UpgradeGuide.md"></fantomas-nav>