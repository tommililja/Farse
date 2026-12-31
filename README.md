![Farse](https://raw.githubusercontent.com/tommililja/Farse/main/logo/farse-128.png)

# Farse
[![NuGet](https://img.shields.io/nuget/v/Farse.svg?label=NuGet)](https://www.nuget.org/packages/Farse)
> Simple, explicit JSON parsing for F#

Inspired by [Thoth.Json](https://github.com/thoth-org/Thoth.Json) and its composability.

Farse uses a computation expression and a few custom operators that simplify defining and building composable, type-safe parsers. It also produces detailed and helpful error messages, aims to keep overhead low, and performs similarly to pure `System.Text.Json` parsing.

## Installation

Farse targets `.NET 10.0` and above.

```shell
dotnet package add Farse
```

## Benchmarks

The benchmarks can be found [here](https://github.com/tommililja/Farse/blob/main/src/Farse.Benchmarks/Benchmarks.fs).

```shell
BenchmarkDotNet v0.16.0-preview.2, macOS 27.3.1 (26C91) [Darwin 27.3.0]
Apple M1 Pro, 1 CPU, 8 logical and 8 physical cores
Memory: 16 GB Total, 0.09 GB Available
.NET SDK 11.0.100
  [Host]     : .NET 11.0.0 (11.0.0, 11.0.26.53018), Arm64 RyuJIT armv8.0-a DEBUG
  DefaultJob : .NET 11.0.0 (11.0.0, 11.0.26.53018), Arm64 RyuJIT armv8.0-a
```

```shell
| Method                      | Mean      | Ratio | Gen0     | Gen1    | Allocated | Alloc Ratio |
|---------------------------- |----------:|------:|---------:|--------:|----------:|------------:|
| System.Text.Json*           |  69.17 us |  0.68 |  10.9863 |  1.4648 |  67.47 KB |        1.23 |
| System.Text.Json            |  84.91 us |  0.83 |   7.2021 |  0.9766 |  44.63 KB |        0.81 |
| Farse                       | 102.17 us |  1.00 |   8.9111 |  1.0986 |  54.78 KB |        1.00 |
| Thoth.Json.System.Text.Json | 188.53 us |  1.85 |  39.7949 |  5.1270 | 244.99 KB |        4.47 |
| Newtonsoft.Json*            | 205.79 us |  2.01 |  41.0156 |  5.6152 | 252.12 KB |        4.60 |
| Newtonsoft.Json             | 257.05 us |  2.52 |  88.3789 | 44.4336 | 542.18 KB |        9.90 |
| Thoth.Json.Net              | 382.18 us |  3.74 | 113.2813 | 66.4063 | 696.61 KB |       12.72 |

* Reflection
```

## Example

The complete example can be found [here](https://github.com/tommililja/Farse/blob/main/src/Farse.Tests/Example.fs).

Given the JSON document:

```json
{
    "id": "c8eae96a-025d-4bc9-88f8-f204e95f2883",
    "name": "Alice",
    "age": null,
    "email": "alice@domain.com",
    "profiles": [
        "01458283-b6e3-4ae7-ae54-a68eb587cdc0",
        "927eb20f-cd62-470c-aafc-c3ce6b9248b0",
        "bf00d1e2-ee53-4969-9507-86bed7e96432"
    ],
    "subscription": {
        "plan": "pro",
        "isCanceled": false,
        "renewsAt": "2026-12-25T10:30:00Z"
    },
    "tags": [
        "beta",
        "verified"
    ]
}
```

We can define a `Parser` like this:

```fsharp
open Farse
open Farse.Operators

module User =
    open Parse

    let parser =
        parser {
            let! id = "id" &= guid |> Parser.map UserId
            and! name = "name" &= string
            and! age = "age" ?= refine byte Age.fromByte
            and! email = "email" &= refine string Email.fromString
            and! profiles = "profiles" &= set profileId // Custom parser example.

            // Inlined parser example.
            and! subscription = "subscription" &= parser {
                let! plan = "plan" &= refine string Plan.fromString
                and! isCanceled = "isCanceled" &= bool
                and! renewsAt = "renewsAt" ?= instant // Custom parser example.

                return {
                    Plan = plan
                    IsCanceled = isCanceled
                    RenewsAt = renewsAt
                }
            }

            and! tags = "tags" &= list (refine string Tag.fromString)

            return {
                Id = id
                Name = name
                Age = age
                Email = email
                Profiles = profiles
                Subscription = subscription
                Tags = tags
            }
        }
```

> Note: Custom parsers are defined in a Parse module, alongside the built-in ones.

For the types:

```fsharp
type UserId = UserId of Guid

module UserId =

    let asString (UserId x) =
        string x

type Age = Age of byte

module Age =

    [<Literal>]
    let private MinAge = 12uy

    let fromByte = function
        | age when age >= MinAge -> Ok <| Age age
        | _ -> Error $"The minimum age is %u{MinAge}."
        
    let asByte (Age x) = x

type Email = Email of string

module Email =

    let fromString = Email >> Ok // Some validation.
        
    let asString (Email x) = x

type ProfileId = ProfileId of Guid

module ProfileId =

    let asString (ProfileId x) =
        string x

type Plan =
    | Pro
    | Standard
    | Free

module Plan =

    let fromString = function
        | "pro" -> Ok Pro
        | "standard" -> Ok Standard
        | "free" -> Ok Free
        | string -> Error $"Plan '%s{string}' not found."

    let asString = function
        | Pro -> "pro"
        | Standard -> "standard"
        | Free -> "free"

type Subscription = {
    Plan: Plan
    IsCanceled: bool
    RenewsAt: Instant option
}

type Tag =
    | Beta
    | Verified

module Tag =

    let fromString = function
        | "beta" -> Ok Beta
        | "verified" -> Ok Verified
        | string -> Error $"Tag '%s{string}' not found."

    let asString = function
        | Beta -> "beta"
        | Verified -> "verified"

type User = {
    Id: UserId
    Name: string
    Age: Age option
    Email: Email
    Profiles: ProfileId Set
    Subscription: Subscription
    Tags: Tag list
}
```

The `Parser<User>` can then be run:

```fsharp
let user =
    User.parser
    |> Parser.parse json
    |> Result.mapError ParserError.asString
    |> Result.defaultWith failwith
```

We can also parse a `Stream` asynchronously:

```fsharp
task {
    let! result =
        User.parser
        |> Parser.parseAsync stream ct
        
    let user =
        result
        |> Result.mapError ParserError.asString
        |> Result.defaultWith failwith

    return user
}
```

## Syntax

The building blocks for defining parsers.

### Paths

Two ways to access properties:

```fsharp
// By property name.
let! name = "name" &= string

// By property path.
let! isCanceled = "subscription.isCanceled" &= bool
```

Use `Prop.key` for property names that contain periods or come from a value:

```fsharp
let! data = Prop.key "file.pdf" &= string
let! data = Prop.key name &= string
```

### Operators

These are optional but have some advantages.

```fsharp
// Parses a required property.
let (&=) = Prop.get
```

```fsharp
// Parses an optional property, returning an option.
let (?=) = Prop.tryGet
```

```fsharp
// Parses an optional property, returning an option option.
let (??=) = Prop.tryGet2
```

Tables that describe operator behavior:

```shell
| Operator          | {}    | { "a": null } | { "a": 1 }    |
|------------------ |------ |-------------- |-------------- |
| "a" &= int        | Error | Error         | 1             |
| "a" &= option int | Error | None          | Some 1        |
| "a" ?= int        | None  | None          | Some 1        |
| "a" ??= int       | None  | Some None     | Some (Some 1) |
```

```shell
| Operator            | {}    | { "a": null } | { "a": {} } | { "a": { "b": null } } | { "a": { "b": 1 } } |
|-------------------- |------ |-------------- |------------ |----------------------- |-------------------- |
| "a.b" &= int        | Error | Error         | Error       | Error                  | 1                   |
| "a.b" &= option int | Error | Error         | Error       | None                   | Some 1              |
| "a.b" ?= int        | None  | None          | None        | None                   | Some 1              |
| "a.b" ??= int       | None  | None          | None        | Some None              | Some (Some 1)       |
```

### Expression

Parsers are immutable and can be reused, so define them once as values.

Use `and!` to collect errors instead of returning on the first:

```fsharp
parser {
    let! x = "x" &= int
    and! y = "y" &= int

    do! "z" &= unit

    if x + y = 0 then
        do! Error "Parser failed."

    return x + y
}
```

Create expensive objects once, outside the `parser { }` expression:

```fsharp
let private pattern = Regex(@"^[^@\s]+@[^@\s]+\.[^@\s]+$", RegexOptions.Compiled)

parser {
    let! name = "name" &= string
    and! email = "email" &= regex pattern // Created once, not on every parse.
    
    return name, email
}
```

Prefer `and!` for independent values, as it performs better than `let!`.

## Parsers

Parse functions can be found in the [`Parse`](https://github.com/tommililja/Farse/blob/main/src/Farse/Parse.fs) module.

### Validation

There are a few different ways to validate parsed values:

```fsharp
let! age = "age" ?= age // Custom parser that uses Age.fromByte.
let! age = "age" ?= refine byte Age.fromByte
let! age = "age" ?= verify byte (fun x -> x >= 12uy) "The minimum age is 12."
```

Validation can also be combined with sequences:

```fsharp
let! tags = "tags" &= list tag
let! tags = "tags" &= list (refine string Tag.fromString)
let! tags = "tags" &= list (verify string (String.IsNullOrWhiteSpace >> not) "Tag was empty.")
```

**Age**

```fsharp
Parser yielded 1 error[s].

  Error[0]:
    at $.age
     | Tried parsing 'Age.
     | The minimum age is 12.
     = 10uy
```

**Tag**

```fsharp
Parser yielded 1 error[s].

  Error[0]:
    at $.tags[0]
     | Tried parsing 'Tag.
     | Tag 'user' not found.
     = "user"
```

### Custom

`Parse.custom` can be used to build parsers for third-party types or to avoid unnecessary operations:

```fsharp
open Farse

module Parse =

    let profileId =
        Parse.custom (fun element ->
            match element.TryGetGuid() with
            | true, guid -> Ok <| ProfileId guid
            | _ -> Error "Expected a Guid string." // Added as details.
        ) ExpectedKind.String

    let instant =
        Parse.custom (fun element ->
            let string = element.GetString()
            match InstantPattern.General.Parse(string) with
            | result when result.Success -> Ok result.Value
            | result -> Error result.Exception.Message // Added as details.
        ) ExpectedKind.String
```
> Note: This is recommended for frequently parsed types.

**ProfileId**

```fsharp
Parser yielded 1 error[s].

  Error[0]:
    at $.profiles[1]
     | Tried parsing 'ProfileId.
     | Expected a Guid string.
     = "invalid"
```

**Instant**

```fsharp
Parser yielded 1 error[s].

  Error[0]:
    at $.subscription.renewsAt
     | Tried parsing 'Instant.
     | The value string does not [...]
     = "202612-25T10:30:00Z"
```

### Combinators

It is easy to build new parsers from existing ones.

A few examples as inspiration:

```fsharp
open Farse

module Parse =

    let trimmed =
        Parse.stringNonEmpty
        |> Parser.map _.Trim()

    let listNonEmpty parser =
        Parse.verify (Parse.list parser) (List.isEmpty >> not) "Expected a non-empty list."

    let flattened parser =
        Parse.list (Parse.list parser)
        |> Parser.map List.concat

    let allowed values parser =
        let set = Set.ofList values
        let names = values |> List.map string |> String.concat ", "
        Parse.verify parser set.Contains $"Expected one of %s{names}."

    let between min max parser =
        Parse.verify parser (fun x -> x >= min && x <= max) $"Expected a value between %A{min} and %A{max}."

    let percentage =
        between 0.0 100.0 Parse.float
```

### One-of

For objects with a string discriminator:

```fsharp
let! x = "prop" &= oneOf "disc" [ "a", a; "b", b ]
```

Which is similar to matching, but less flexible:

```fsharp
let! disc = "prop.disc" &= string
let! x =
    match disc with
    | "a" -> "prop" &= a
    | "b" -> "prop" &= b
    | x -> Parser.fail $"Unknown discriminator '%s{x}'."
```

We can also try each `Parser` in order:

```fsharp
let! x = "prop" &= attempt [ a; b ]
```

### Recursive

Use `Parse.delay` to define recursive parsers:

```fsharp
type Tree =
    | Leaf of int
    | Branch of Tree * Tree

let rec tree () =
    oneOf "type" [
        "leaf",
            parser {
                let! value = "value" &= int
                return Leaf value
            }
        "branch",
            parser {
                let! left = "left" &= delay tree
                and! right = "right" &= delay tree
                return Branch (left, right)
            }
    ]
```

Parsers can also reference each other:

```fsharp
type Value = {
    Id: string
    Fields: Field array
}

and Field = {
    Name: string
    Values: Value array
}

let rec value () =
    parser {
        let! id = "id" &= string
        and! fields = "fields" &= array (delay field)
        return { Id = id; Fields = fields }
    }

and field () =
    parser {
        let! name = "name" &= string
        and! values = "values" &= array (delay value)
        return { Name = name; Values = values }
    }
```

## Errors

More examples can be found [here](https://github.com/tommililja/Farse/tree/main/src/Farse.Tests/Verify).

`ParserError` can be converted to a formatted string:

```fsharp
let msg = ParserError.asString error
```

We can also build custom error messages:

```fsharp
let msg =
    match error with
    | ParserError.Json exn -> $"Parser failed: %s{exn.Message}" // Invalid JSON.
    | ParserError.Errors list ->
        list
        |> List.map (_.Path >> JsonPath.asString >> sprintf "Parser failed at: %s")
        |> String.concat "\n"
```

With the available information:

```fsharp
type ParseError = {
    Path: JsonPath          // Path where the error occurred.
    Index: int option       // Index in the innermost array.
    Details: string         // Parsing or validation error details.
    Value: string option    // Raw JSON value or the parsed value.
    Type: Type              // Type that was being parsed.
    Exn: exn option         // Exception, if one occurred.
    Contexts: string list   // Contexts the error passed through.
}
```

Adding a context to a `Parser`:

```fsharp
module User =

    let parser =
        parser { ... }
        |> Parser.context "User"
```

This can be very useful when parsing, for example, one-ofs.

> Note: Parsing _should_ not throw, but creating some parsers throws on invalid arguments.

## Creating JSON

We can create JSON structures using the [`Json`](https://github.com/tommililja/Farse/blob/main/src/Farse/Json.fs) type.

This example builds an object and converts it to an indented string:

```fsharp
open Farse

module User =

    let asJson user =
        JObj [
            "id", JStr (UserId.asString user.Id)
            "name", JStr user.Name
            "age", JNum.option Age.asByte user.Age
            "email", JStr (Email.asString user.Email)
            "profiles", JStr.array ProfileId.asString user.Profiles
            "subscription",
                JObj [
                    "plan", JStr (Plan.asString user.Subscription.Plan)
                    "isCanceled", JBit user.Subscription.IsCanceled
                    "renewsAt", JStr.option Instant.asString user.Subscription.RenewsAt
                ]
            "tags", JStr.array Tag.asString user.Tags
        ]

    let asJsonString =
        asJson >> Json.asString Indented
```
> Note: JNum uses implicit conversions. Use JNum.number<int> to be explicit.

Which is the same as:

```fsharp
let asJson user =
    JObj [
        "id", JStr (UserId.asString user.Id)
        "name", JStr user.Name
        "age",
            user.Age
            |> Option.map (Age.asByte >> JNum.number)
            |> Option.defaultValue JNil
        "email", JStr (Email.asString user.Email)
        "profiles",
            user.Profiles
            |> List.ofSeq
            |> List.map (ProfileId.asString >> JStr)
            |> JArr
        "subscription",
            JObj [
                "plan", JStr (Plan.asString user.Subscription.Plan)
                "isCanceled", JBit user.Subscription.IsCanceled
                "renewsAt",
                    user.Subscription.RenewsAt
                    |> Option.map (Instant.asString >> JStr)
                    |> Option.defaultValue JNil
            ]
        "tags",
            user.Tags
            |> List.map (Tag.asString >> JStr)
            |> JArr
    ]
```

### Parsing

Parsing a string:

```fsharp
let json =
    string
    |> Json.fromString
    |> Result.defaultWith (_.Message >> failwith)
```

Parsing a `Stream` asynchronously:

```fsharp
task {
    let! result = Json.fromStreamAsync token stream
    return result |> Result.defaultWith (_.Message >> failwith)
}
```

### Converting

Converting a `Json` to a string:

```fsharp
type JsonFormat =
    | Indented
    | Custom of JsonWriterOptions
    | Raw
```

```fsharp
let string = Json.asString Indented json
```

Writing directly to a `Stream` or `IBufferWriter` asynchronously:

```fsharp
task {
    use writer = new Utf8JsonWriter(ctx.Response.BodyWriter)
    Json.writeTo writer json
    do! writer.FlushAsync()
}
```

### Comparison

There are a few different ways to compare `Json` values:

```fsharp
// Structural, compares the JSON as written.
let equal = x = y
```

```fsharp
// Ignores property order and compares numbers by value.
let equal = Json.equal x y
```

```fsharp
// Same as Json.equal, but returns a diff message.
match Json.diff x y with
| Some msg -> failwith msg
| None -> ()
```

## Contributing

Bug reports, feature requests, and pull requests are welcome.

See [CONTRIBUTING.md](CONTRIBUTING.md).
