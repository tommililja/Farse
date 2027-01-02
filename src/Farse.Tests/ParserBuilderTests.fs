namespace Farse.Tests

open Expecto.Flip
open Xunit
open Farse

module ParserBuilderTests =

    let private example =
        parser {
            let! x = Prop.get "x" Parse.int
            and! y = Prop.get "y" Parse.int

            do! Prop.get "z" Parse.unit

            if x = 0 then
                do! Error "Parser failed."

            let! z = Ok 5

            return x + y + z
        }

    let private missing name =
        $"$.%s{name}", [], typeof<int>, "Missing required property.", None

    [<Fact>]
    let ``Should parse with let!, and!, do! and if`` () =
        let expected = 8
        let actual =
            example
            |> Parser.parse """{ "x": 1, "y": 2, "z": null }"""
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should fail when x = 0 is reached`` () =
        let expected = [ "$", [], typeof<unit>, "Parser failed.", None ]
        let actual =
            example
            |> Parser.parse """{ "x": 0, "y": 2, "z": null }"""
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should not run the code after a failed if check`` () =
        let expected = [ "$", [], typeof<unit>, "x was zero.", None ]
        let actual =
            parser {
                let! x = Prop.get "x" Parse.int

                if x = 0 then
                    do! Error "x was zero."

                return 10 / x
            }
            |> Parser.parse """{ "x": 0 }"""
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should collect errors with and!`` () =
        let expected = [
            "$.x", [], typeof<int>, "Missing required property.", None
            "$.y", [], typeof<int>, "Missing required property.", None
        ]
        let actual =
            example
            |> Parser.parse "{}"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should collect errors from 3 sources`` () =
        let expected = [ missing "a"; missing "b"; missing "c" ]
        let actual =
            parser {
                let! a = Prop.get "a" Parse.int
                and! b = Prop.get "b" Parse.int
                and! c = Prop.get "c" Parse.int
                return a + b + c
            }
            |> Parser.parse "{}"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should collect errors from 3 sources followed by do!`` () =
        let expected = [ missing "a"; missing "b"; missing "c" ]
        let actual =
            parser {
                let! a = Prop.get "a" Parse.int
                and! b = Prop.get "b" Parse.int
                and! c = Prop.get "c" Parse.int
                do! Ok ()
                return a + b + c
            }
            |> Parser.parse "{}"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should collect errors from 4 sources`` () =
        let expected = [ missing "a"; missing "b"; missing "c"; missing "d" ]
        let actual =
            parser {
                let! a = Prop.get "a" Parse.int
                and! b = Prop.get "b" Parse.int
                and! c = Prop.get "c" Parse.int
                and! d = Prop.get "d" Parse.int
                return a + b + c + d
            }
            |> Parser.parse "{}"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should collect errors from 4 sources followed by do!`` () =
        let expected = [ missing "a"; missing "b"; missing "c"; missing "d" ]
        let actual =
            parser {
                let! a = Prop.get "a" Parse.int
                and! b = Prop.get "b" Parse.int
                and! c = Prop.get "c" Parse.int
                and! d = Prop.get "d" Parse.int
                do! Ok ()
                return a + b + c + d
            }
            |> Parser.parse "{}"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should collect errors from 5 sources`` () =
        let expected = [ missing "a"; missing "b"; missing "c"; missing "d"; missing "e" ]
        let actual =
            parser {
                let! a = Prop.get "a" Parse.int
                and! b = Prop.get "b" Parse.int
                and! c = Prop.get "c" Parse.int
                and! d = Prop.get "d" Parse.int
                and! e = Prop.get "e" Parse.int
                return a + b + c + d + e
            }
            |> Parser.parse "{}"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should collect errors from 5 sources followed by do!`` () =
        let expected = [ missing "a"; missing "b"; missing "c"; missing "d"; missing "e" ]
        let actual =
            parser {
                let! a = Prop.get "a" Parse.int
                and! b = Prop.get "b" Parse.int
                and! c = Prop.get "c" Parse.int
                and! d = Prop.get "d" Parse.int
                and! e = Prop.get "e" Parse.int
                do! Ok ()
                return a + b + c + d + e
            }
            |> Parser.parse "{}"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should collect errors from 6 sources`` () =
        let expected = [ missing "a"; missing "b"; missing "c"; missing "d"; missing "e"; missing "f" ]
        let actual =
            parser {
                let! a = Prop.get "a" Parse.int
                and! b = Prop.get "b" Parse.int
                and! c = Prop.get "c" Parse.int
                and! d = Prop.get "d" Parse.int
                and! e = Prop.get "e" Parse.int
                and! f = Prop.get "f" Parse.int
                return a + b + c + d + e + f
            }
            |> Parser.parse "{}"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should stop at the first error with let!`` () =
        let expected = [ missing "x" ]
        let actual =
            parser {
                let! x = Prop.get "x" Parse.int
                let! y = Prop.get "y" Parse.int
                return x + y
            }
            |> Parser.parse "{}"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should parse with return!`` () =
        let expected = 1
        let actual =
            parser {
                return! Parse.int
            }
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual