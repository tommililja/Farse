namespace Farse.Tests

open System
open Xunit
open Farse

module ParserErrorTests =

    [<Fact>]
    let ``Should format an error with a value`` () =
        let expected =
            """
                Parser yielded 1 error[s].

                  Error[0]:
                    at $
                     | Tried parsing 'int.
                     | Expected Number, but got Bool.
                     = true
            """
        let actual =
            Parse.int
            |> Parser.parse "true"
        Expect.parserErrorMessage expected actual

    [<Fact>]
    let ``Should format an error without a value`` () =
        let expected =
            """
                Parser yielded 1 error[s].

                  Error[0]:
                    at $.prop
                     | Tried parsing 'int.
                     | Missing required property.
            """
        let actual =
            Prop.get "prop" Parse.int
            |> Parser.parse "{}"
        Expect.parserErrorMessage expected actual

    [<Fact>]
    let ``Should format an error without details`` () =
        let parser:Parser<int> = Parser.fail String.Empty
        let expected =
            """
                Parser yielded 1 error[s].

                  Error[0]:
                    at $
                     | Tried parsing 'int.
                     = 1
            """
        let actual =
            parser
            |> Parser.parse "1"
        Expect.parserErrorMessage expected actual

    [<Fact>]
    let ``Should format the path of an array item`` () =
        let expected =
            """
                Parser yielded 1 error[s].

                  Error[0]:
                    at $.prop[1]
                     | Tried parsing 'int.
                     | Expected Number, but got String.
                     = "2"
            """
        let actual =
            Prop.get "prop" (Parse.list Parse.int)
            |> Parser.parse """{ "prop": [ 1, "2" ] }"""
        Expect.parserErrorMessage expected actual

    [<Fact>]
    let ``Should format a context`` () =
        let parser:Parser<int> = Parser.fail "msg"
        let expected =
            """
                Parser yielded 1 error[s].

                  Error[0]:
                    at $
                     | In Context.
                     | Tried parsing 'int.
                     | msg
                     = 1
            """
        let actual =
            parser
            |> Parser.context "Context"
            |> Parser.parse "1"
        Expect.parserErrorMessage expected actual

    [<Fact>]
    let ``Should format nested contexts`` () =
        let inner:Parser<int> =
            "msg"
            |> Parser.fail
            |> Parser.context "Inner"
        let expected =
            """
                Parser yielded 1 error[s].

                  Error[0]:
                    at $.prop
                     | In Outer > Inner.
                     | Tried parsing 'int.
                     | msg
                     = 1
            """
        let actual =
            Prop.get "prop" inner
            |> Parser.context "Outer"
            |> Parser.parse """{ "prop": 1 }"""
        Expect.parserErrorMessage expected actual

    [<Fact>]
    let ``Should format multiple errors`` () =
        let expected =
            """
                Parser yielded 2 error[s].

                  Error[0]:
                    at $.a
                     | Tried parsing 'int.
                     | Missing required property.

                  Error[1]:
                    at $.b
                     | Tried parsing 'int.
                     | Missing required property.
            """
        let actual =
            parser {
                let! a = Prop.get "a" Parse.int
                and! b = Prop.get "b" Parse.int
                return a + b
            }
            |> Parser.parse "{}"
        Expect.parserErrorMessage expected actual

    [<Fact>]
    let ``Should format an invalid JSON error`` () =
        let expected = "Could not parse JSON: 'i' is an invalid start of a value. LineNumber: 0 | BytePositionInLine: 0."
        let actual =
            Parse.int
            |> Parser.parse "invalid"
        Expect.parserErrorMessage expected actual