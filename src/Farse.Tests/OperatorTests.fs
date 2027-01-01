namespace Farse.Tests

open Expecto.Flip
open Xunit
open Farse
open Farse.Operators

module OperatorTests =

    let private run json parser =
        match Parser.parse json parser with
        | Ok x -> sprintf "%A" x
        | Error (ParserError.Errors errors) ->
            errors
            |> List.map (fun e -> $"%s{JsonPath.asString e.Path}: %s{e.Details}")
            |> String.concat "\n"
        | Error (ParserError.Json exn) -> failwith $"Expected valid JSON: %s{exn.Message}"

    module Properties =

        [<Theory>]
        [<InlineData("{}", "$.a: Missing required property.")>]
        [<InlineData("""{ "a": null }""", "$.a: Expected Number, but got Null.")>]
        [<InlineData("""{ "a": 1 }""", "1")>]
        [<InlineData("""{ "a": "x" }""", "$.a: Expected Number, but got String.")>]
        let ``"a" &= int`` (json:string, expected:string) =
            let actual =
                "a" &= Parse.int
                |> run json
            Expect.equal Msg.none expected actual

        [<Theory>]
        [<InlineData("{}", "$.a: Missing required property.")>]
        [<InlineData("""{ "a": null }""", "None")>]
        [<InlineData("""{ "a": 1 }""", "Some 1")>]
        [<InlineData("""{ "a": "x" }""", "$.a: Expected Number, but got String.")>]
        let ``"a" &= option int`` (json:string, expected:string) =
            let actual =
                "a" &= Parse.option Parse.int
                |> run json
            Expect.equal Msg.none expected actual

        [<Theory>]
        [<InlineData("{}", "None")>]
        [<InlineData("""{ "a": null }""", "None")>]
        [<InlineData("""{ "a": 1 }""", "Some 1")>]
        [<InlineData("""{ "a": "x" }""", "$.a: Expected Number, but got String.")>]
        let ``"a" ?= int`` (json:string, expected:string) =
            let actual =
                "a" ?= Parse.int
                |> run json
            Expect.equal Msg.none expected actual

        [<Theory>]
        [<InlineData("{}", "None")>]
        [<InlineData("""{ "a": null }""", "Some None")>]
        [<InlineData("""{ "a": 1 }""", "Some (Some 1)")>]
        [<InlineData("""{ "a": "x" }""", "$.a: Expected Number, but got String.")>]
        let ``"a" ??= int`` (json:string, expected:string) =
            let actual =
                "a" ??= Parse.int
                |> run json
            Expect.equal Msg.none expected actual

    module NestedProperties =

        [<Theory>]
        [<InlineData("{}", "$.a: Missing required property.")>]
        [<InlineData("""{ "a": null }""", "$.a: Expected Object, but got Null.")>]
        [<InlineData("""{ "a": {} }""", "$.a.b: Missing required property.")>]
        [<InlineData("""{ "a": { "b": null } }""", "$.a.b: Expected Number, but got Null.")>]
        [<InlineData("""{ "a": { "b": 1 } }""", "1")>]
        [<InlineData("""{ "a": { "b": "x" } }""", "$.a.b: Expected Number, but got String.")>]
        [<InlineData("""{ "a": 1 }""", "$.a: Expected Object, but got Number.")>]
        let ``"a.b" &= int`` (json:string, expected:string) =
            let actual =
                "a.b" &= Parse.int
                |> run json
            Expect.equal Msg.none expected actual

        [<Theory>]
        [<InlineData("{}", "$.a: Missing required property.")>]
        [<InlineData("""{ "a": null }""", "$.a: Expected Object, but got Null.")>]
        [<InlineData("""{ "a": {} }""", "$.a.b: Missing required property.")>]
        [<InlineData("""{ "a": { "b": null } }""", "None")>]
        [<InlineData("""{ "a": { "b": 1 } }""", "Some 1")>]
        [<InlineData("""{ "a": { "b": "x" } }""", "$.a.b: Expected Number, but got String.")>]
        [<InlineData("""{ "a": 1 }""", "$.a: Expected Object, but got Number.")>]
        let ``"a.b" &= option int`` (json:string, expected:string) =
            let actual =
                "a.b" &= Parse.option Parse.int
                |> run json
            Expect.equal Msg.none expected actual

        [<Theory>]
        [<InlineData("{}", "None")>]
        [<InlineData("""{ "a": null }""", "None")>]
        [<InlineData("""{ "a": {} }""", "None")>]
        [<InlineData("""{ "a": { "b": null } }""", "None")>]
        [<InlineData("""{ "a": { "b": 1 } }""", "Some 1")>]
        [<InlineData("""{ "a": { "b": "x" } }""", "$.a.b: Expected Number, but got String.")>]
        [<InlineData("""{ "a": 1 }""", "$.a: Expected Object, but got Number.")>]
        let ``"a.b" ?= int`` (json:string, expected:string) =
            let actual =
                "a.b" ?= Parse.int
                |> run json
            Expect.equal Msg.none expected actual

        [<Theory>]
        [<InlineData("{}", "None")>]
        [<InlineData("""{ "a": null }""", "None")>]
        [<InlineData("""{ "a": {} }""", "None")>]
        [<InlineData("""{ "a": { "b": null } }""", "Some None")>]
        [<InlineData("""{ "a": { "b": 1 } }""", "Some (Some 1)")>]
        [<InlineData("""{ "a": { "b": "x" } }""", "$.a.b: Expected Number, but got String.")>]
        [<InlineData("""{ "a": 1 }""", "$.a: Expected Object, but got Number.")>]
        let ``"a.b" ??= int`` (json:string, expected:string) =
            let actual =
                "a.b" ??= Parse.int
                |> run json
            Expect.equal Msg.none expected actual

    module Mixed =

        [<Theory>]
        [<InlineData("{}", "None")>]
        [<InlineData("""{ "a": null }""", "None")>]
        [<InlineData("""{ "a": {} }""", "$.a.b: Missing required property.")>]
        [<InlineData("""{ "a": { "b": null } }""", "$.a.b: Expected Number, but got Null.")>]
        [<InlineData("""{ "a": { "b": 1 } }""", "Some 1")>]
        let ``"a" ?= ("b" &= int)`` (json:string, expected:string) =
            let actual =
                "a" ?= ("b" &= Parse.int)
                |> run json
            Expect.equal Msg.none expected actual

        [<Theory>]
        [<InlineData("{}", "$.a: Missing required property.")>]
        [<InlineData("""{ "a": null }""", "$.a: Expected Object, but got Null.")>]
        [<InlineData("""{ "a": {} }""", "None")>]
        [<InlineData("""{ "a": { "b": null } }""", "None")>]
        [<InlineData("""{ "a": { "b": 1 } }""", "Some 1")>]
        let ``"a" &= ("b" ?= int)`` (json:string, expected:string) =
            let actual =
                "a" &= ("b" ?= Parse.int)
                |> run json
            Expect.equal Msg.none expected actual