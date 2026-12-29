namespace Farse.Tests

open System
open System.Buffers
open System.IO
open System.Text.Json
open System.Threading
open Expecto.Flip
open Xunit
open Farse

module ParserTests =

    let private options =
        JsonDocumentOptions (
            AllowTrailingCommas = false
        )

    [<Fact>]
    let ``Should run parser against an element`` () =
        let expected = ()
        let actual =
            Parse.unit
            |> Parser.run (JsonElement.parse "null")
            |> Expect.wantOk $"Expected %s{nameof Parser.run} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should create Parser from value`` () =
        let expected = ()
        let actual =
            expected
            |> Parser.from
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should create Parser from Result`` () =
        let expected = ()
        let actual =
            Ok expected
            |> Parser.fromResult
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should create Parser from Result that fails`` () =
        let parser:Parser<int> = Error "msg" |> Parser.fromResult
        parser
        |> Parser.parse "1"
        |> Expect.parserError

    [<Fact>]
    let ``Should create Parser that fails`` () =
        let parser:Parser<int> = "msg" |> Parser.fail
        parser
        |> Parser.parse "1"
        |> Expect.parserError

    [<Fact>]
    let ``Should recover with a default value when a Parser fails`` () =
        let expected = 1
        let actual =
            Parser.fail "msg"
            |> Parser.recover 1
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should not recover with a default value when a Parser succeeds`` () =
        let expected = 1
        let actual =
            Parse.int
            |> Parser.recover 2
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should bind parsers`` () =
        let expected = 2
        let actual =
            Parse.int
            |> Parser.bind (fun x -> Parser.from (x + 1))
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should map Parser value`` () =
        let expected = "1"
        let actual =
            Parse.int
            |> Parser.map string
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should ignore Parser value`` () =
        let expected = ()
        let actual =
            Parse.int
            |> Parser.ignore<int>
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should not ignore Parser value when a Parser fails`` () =
        Parser.fail "msg"
        |> Parser.ignore<int>
        |> Parser.parse "1"
        |> Expect.parserError

    [<Fact>]
    let ``Should set default value when None`` () =
        let expected = 1
        let actual =
            Parse.option Parse.int
            |> Parser.defaultValue 1
            |> Parser.parse "null"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should not set default value when Some`` () =
        let expected = 1
        let actual =
            Parse.option Parse.int
            |> Parser.defaultValue 2
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should not set default value when a Parser fails`` () =
        Parser.fail "msg"
        |> Parser.defaultValue 1
        |> Parser.parse "1"
        |> Expect.parserError

    [<Fact>]
    let ``Should get default value when None`` () =
        let expected = 1
        let actual =
            Parse.option Parse.int
            |> Parser.defaultWith (fun () -> 1)
            |> Parser.parse "null"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should not get default value when Some`` () =
        let expected = 1
        let actual =
            Parse.option Parse.int
            |> Parser.defaultWith (fun () -> 2)
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should not get default value when a Parser fails`` () =
        Parser.fail "msg"
        |> Parser.defaultWith (fun () -> 1)
        |> Parser.parse "1"
        |> Expect.parserError

    [<Fact>]
    let ``Should not add context when a Parser succeeds`` () =
        let expected = 1
        let actual =
            Parse.int
            |> Parser.context "Context"
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should add context when a Parser fails`` () =
        let parser:Parser<int> = Parser.fail "msg"
        parser
        |> Parser.context "Context"
        |> Parser.parse "1"
        |> Expect.parserError

    [<Fact>]
    let ``Should add nested contexts outermost first`` () =
        let inner:Parser<int> = Parser.fail "msg" |> Parser.context "Inner"
        Prop.get "prop" inner
        |> Parser.context "Outer"
        |> Parser.parse """{ "prop": 1 }"""
        |> Expect.parserError

    [<Fact>]
    let ``Should add context to all errors`` () =
        parser {
            let! a = Prop.get "a" Parse.int
            and! b = Prop.get "b" Parse.int
            return a + b
        }
        |> Parser.context "Context"
        |> Parser.parse "{}"
        |> Expect.parserError

    module Parse =

        [<Fact>]
        let ``Should parse JSON`` () =
            let expected = 1
            let actual =
                Parse.int
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing invalid JSON`` () =
            Parse.int
            |> Parser.parse "invalid"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing a null string`` () =
            Parse.int
            |> Parser.parse null
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing an empty string`` () =
            Parse.int
            |> Parser.parse String.Empty
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing JSON that is not allowed`` () =
            Parse.list Parse.int
            |> Parser.parseWith "[ 1, 2, 3, ]" options
            |> Expect.parserError

        [<Fact>]
        let ``Should not catch exceptions from functions`` () =
            Expect.throwsT<InvalidOperationException> $"Expected %s{nameof Parser.parse} to throw." (fun () ->
                let result:Result<int, ParserError> =
                    Parse.int
                    |> Parser.map (fun _ -> raise <| InvalidOperationException())
                    |> Parser.parse "1"
                ignore result
            )

    module ParseAsync =

        [<Fact>]
        let ``Should parse JSON`` () =
            Parse.int
            |> Parser.parseAsync (MemoryStream.ofString "1") CancellationToken.None
            |> Task.map (fun x ->
                let expected = 1
                let actual = Expect.wantOk $"Expected %s{nameof Parser.parseAsync} to succeed." x
                Expect.equal Msg.none expected actual
            )

        [<Fact>]
        let ``Should fail when parsing invalid JSON`` () =
            Parse.int
            |> Parser.parseAsync (MemoryStream.ofString "invalid") CancellationToken.None
            |> Task.bind Expect.parserError

        [<Fact>]
        let ``Should fail when parsing a null stream`` () =
            Parse.int
            |> Parser.parseAsync null CancellationToken.None
            |> Task.bind Expect.parserError

        [<Fact>]
        let ``Should fail when parsing an empty string`` () =
            Parse.int
            |> Parser.parseAsync (MemoryStream.ofString String.Empty) CancellationToken.None
            |> Task.bind Expect.parserError

        [<Fact>]
        let ``Should fail when parsing JSON that is not allowed`` () =
            Parse.int
            |> Parser.parseWithAsync (MemoryStream.ofString "[ 1, 2, 3, ]") options CancellationToken.None
            |> Task.bind Expect.parserError

        [<Fact>]
        let ``Should fail when a string is not UTF-8`` () =
            Parse.string
            |> Parser.parseAsync (new MemoryStream(Bytes.latin1)) CancellationToken.None
            |> Task.bind Expect.parserError

    module ParseBytes =

        [<Fact>]
        let ``Should parse JSON`` () =
            let expected = 1
            let actual =
                Parse.int
                |> Parser.parseBytes (String.asBytes "1")
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing invalid JSON`` () =
            Parse.int
            |> Parser.parseBytes (String.asBytes "invalid")
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing a null string`` () =
            Parse.int
            |> Parser.parseBytes null
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing an empty string`` () =
            Parse.int
            |> Parser.parseBytes (String.asBytes String.Empty)
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing JSON that is not allowed`` () =
            Parse.int
            |> Parser.parseBytesWith (String.asBytes "[ 1, 2, 3, ]") options
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when a string is not UTF-8`` () =
            Parse.string
            |> Parser.parseBytes Bytes.latin1
            |> Expect.parserError

    module ParseMemory =

        [<Fact>]
        let ``Should parse JSON`` () =
            let expected = 1
            let actual =
                Parse.int
                |> Parser.parseMemory (ReadOnlyMemory.ofString "1")
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing invalid JSON`` () =
            Parse.int
            |> Parser.parseMemory (ReadOnlyMemory.ofString "invalid")
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing an empty string`` () =
            Parse.int
            |> Parser.parseMemory (ReadOnlyMemory.ofString String.Empty)
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing JSON that is not allowed`` () =
            Parse.int
            |> Parser.parseMemoryWith (ReadOnlyMemory.ofString "[ 1, 2, 3, ]") options
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when a string is not UTF-8`` () =
            Parse.string
            |> Parser.parseMemory (ReadOnlyMemory<byte>(Bytes.latin1))
            |> Expect.parserError

    module ParseSequence =

        [<Fact>]
        let ``Should parse JSON`` () =
            let expected = 1
            let actual =
                Parse.int
                |> Parser.parseSequence (ReadOnlySequence.ofString "1")
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing invalid JSON`` () =
            Parse.int
            |> Parser.parseSequence (ReadOnlySequence.ofString "invalid")
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing an empty string`` () =
            Parse.int
            |> Parser.parseSequence (ReadOnlySequence.ofString String.Empty)
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing JSON that is not allowed`` () =
            Parse.int
            |> Parser.parseSequenceWith (ReadOnlySequence.ofString "[ 1, 2, 3, ]") options
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when a string is not UTF-8`` () =
            Parse.string
            |> Parser.parseSequence (ReadOnlySequence<byte>(Bytes.latin1))
            |> Expect.parserError