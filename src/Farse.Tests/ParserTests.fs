namespace Farse.Tests

open System
open System.Buffers
open System.IO
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Expecto.Flip
open Xunit
open Farse

module ParserTests =

    let private noTrailingCommas =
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
        let expected = 2
        let actual =
            expected
            |> Parser.from
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should create Parser from Result`` () =
        let expected = 2
        let actual =
            Ok expected
            |> Parser.fromResult
            |> Parser.parse "1"
            |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should create Parser from Result that fails`` () =
        let parser:Parser<int> =
            Error "msg"
            |> Parser.fromResult
        let expected = [ "$", [], typeof<int>, "msg", Some "1" ]
        let actual =
            parser
            |> Parser.parse "1"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should create Parser that fails`` () =
        let parser:Parser<int> = Parser.fail "msg"
        let expected = [ "$", [], typeof<int>, "msg", Some "1" ]
        let actual =
            parser
            |> Parser.parse "1"
        Expect.parserErrors expected actual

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
    let ``Should not bind parsers when a Parser fails`` () =
        let parser:Parser<int> = Parser.fail "msg"
        let expected = [ "$", [], typeof<int>, "msg", Some "1" ]
        let actual =
            parser
            |> Parser.bind (fun x -> Parser.from (x + 1))
            |> Parser.parse "1"
        Expect.parserErrors expected actual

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
    let ``Should not map Parser value when a Parser fails`` () =
        let parser:Parser<int> = Parser.fail "msg"
        let expected = [ "$", [], typeof<int>, "msg", Some "1" ]
        let actual =
            parser
            |> Parser.map string
            |> Parser.parse "1"
        Expect.parserErrors expected actual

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
        let expected = [ "$", [], typeof<int>, "msg", Some "1" ]
        let actual =
            Parser.fail "msg"
            |> Parser.ignore<int>
            |> Parser.parse "1"
        Expect.parserErrors expected actual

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
        let expected = [ "$", [], typeof<int option>, "msg", Some "1" ]
        let actual =
            Parser.fail "msg"
            |> Parser.defaultValue 1
            |> Parser.parse "1"
        Expect.parserErrors expected actual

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
        let expected = [ "$", [], typeof<int option>, "msg", Some "1" ]
        let actual =
            Parser.fail "msg"
            |> Parser.defaultWith (fun () -> 1)
            |> Parser.parse "1"
        Expect.parserErrors expected actual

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
        let expected = [ "$", [ "Context" ], typeof<int>, "msg", Some "1" ]
        let actual =
            parser
            |> Parser.context "Context"
            |> Parser.parse "1"
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should add nested contexts outermost first`` () =
        let inner:Parser<int> =
            Parser.fail "msg"
            |> Parser.context "Inner"
        let expected = [ "$.prop", [ "Outer"; "Inner" ], typeof<int>, "msg", Some "1" ]
        let actual =
            Prop.get "prop" inner
            |> Parser.context "Outer"
            |> Parser.parse """{ "prop": 1 }"""
        Expect.parserErrors expected actual

    [<Fact>]
    let ``Should add context to all errors`` () =
        let expected = [
            "$.a", [ "Context" ], typeof<int>, "Missing required property.", None
            "$.b", [ "Context" ], typeof<int>, "Missing required property.", None
        ]
        let actual =
            parser {
                let! a = Prop.get "a" Parse.int
                and! b = Prop.get "b" Parse.int
                return a + b
            }
            |> Parser.context "Context"
            |> Parser.parse "{}"
        Expect.parserErrors expected actual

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
        let ``Should allow trailing commas and comments by default`` () =
            let expected = [ 1; 2 ]
            let actual =
                Parse.list Parse.int
                |> Parser.parse "[ 1, /* two */ 2, ]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing invalid JSON`` () =
            let expected = "'i' is an invalid start of a value. LineNumber: 0 | BytePositionInLine: 0."
            let actual =
                Parse.int
                |> Parser.parse "invalid"
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when parsing a null string`` () =
            let expected = "Value cannot be null. (Parameter 'json')"
            let actual =
                Parse.int
                |> Parser.parse null
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when parsing an empty string`` () =
            let expected = "The input does not contain any JSON tokens. Expected the input to start with a valid JSON token, when isFinalBlock is true. LineNumber: 0 | BytePositionInLine: 0."
            let actual =
                Parse.int
                |> Parser.parse String.Empty
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when parsing JSON that is not allowed`` () =
            let expected = "The JSON array contains a trailing comma at the end which is not supported in this mode. Change the reader options. LineNumber: 0 | BytePositionInLine: 11."
            let actual =
                Parse.list Parse.int
                |> Parser.parseWith "[ 1, 2, 3, ]" noTrailingCommas
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should not catch exceptions from functions`` () =
            let actual () =
                let result:Result<int, ParserError> =
                    Parse.int
                    |> Parser.map (fun _ -> raise <| InvalidOperationException())
                    |> Parser.parse "1"
                ignore result
            Expect.throwsT<InvalidOperationException> $"Expected %s{nameof Parser.parse} to throw." actual

    module ParseAsync =

        [<Fact>]
        let ``Should parse JSON`` () =
            task {
                let expected = 1
                let! actual =
                    Parse.int
                    |> Parser.parseAsync (MemoryStream.ofString "1") CancellationToken.None
                    |> Task.map (Expect.wantOk $"Expected %s{nameof Parser.parseAsync} to succeed.")
                Expect.equal Msg.none expected actual
            }

        [<Fact>]
        let ``Should allow trailing commas and comments by default`` () =
            task {
                let expected = [ 1; 2 ]
                let! actual =
                    Parse.list Parse.int
                    |> Parser.parseAsync (MemoryStream.ofString "[ 1, /* two */ 2, ]") CancellationToken.None
                    |> Task.map (Expect.wantOk $"Expected %s{nameof Parser.parseAsync} to succeed.")
                Expect.equal Msg.none expected actual
            }

        [<Fact>]
        let ``Should throw when the token is cancelled`` () =
            task {
                let actual () =
                    Parse.int
                    |> Parser.parseAsync (MemoryStream.ofString "1") (CancellationToken true)
                let! _ = Assert.ThrowsAnyAsync<OperationCanceledException>(fun () -> actual () :> Task)
                ()
            }

        [<Fact>]
        let ``Should fail when parsing invalid JSON`` () =
            task {
                let expected = "'i' is an invalid start of a value. LineNumber: 0 | BytePositionInLine: 0."
                let! actual =
                    Parse.int
                    |> Parser.parseAsync (MemoryStream.ofString "invalid") CancellationToken.None
                Expect.invalidJson expected actual
            }

        [<Fact>]
        let ``Should fail when parsing a null stream`` () =
            task {
                let expected = "Value cannot be null. (Parameter 'utf8Json')"
                let! actual =
                    Parse.int
                    |> Parser.parseAsync null CancellationToken.None
                Expect.invalidJson expected actual
            }

        [<Fact>]
        let ``Should fail when parsing an empty string`` () =
            task {
                let expected = "The input does not contain any JSON tokens. Expected the input to start with a valid JSON token, when isFinalBlock is true. LineNumber: 0 | BytePositionInLine: 0."
                let! actual =
                    Parse.int
                    |> Parser.parseAsync (MemoryStream.ofString String.Empty) CancellationToken.None
                Expect.invalidJson expected actual
            }

        [<Fact>]
        let ``Should fail when parsing JSON that is not allowed`` () =
            task {
                let expected = "The JSON array contains a trailing comma at the end which is not supported in this mode. Change the reader options. LineNumber: 0 | BytePositionInLine: 11."
                let! actual =
                    Parse.list Parse.int
                    |> Parser.parseWithAsync (MemoryStream.ofString "[ 1, 2, 3, ]") noTrailingCommas CancellationToken.None
                Expect.invalidJson expected actual
            }

        [<Fact>]
        let ``Should fail when a string is not UTF-8`` () =
            task {
                let expected = "Cannot transcode invalid UTF-8 JSON text to UTF-16 string."
                let! actual =
                    Parse.string
                    |> Parser.parseAsync (MemoryStream.ofBytes TestData.latin1Bytes) CancellationToken.None
                Expect.invalidJson expected actual
            }

    module ParseBytes =

        [<Fact>]
        let ``Should parse JSON`` () =
            let expected = 1
            let actual =
                Parse.int
                |> Parser.parseBytes (String.asBytes "1")
                |> Expect.wantOk $"Expected %s{nameof Parser.parseBytes} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should allow trailing commas and comments by default`` () =
            let expected = [ 1; 2 ]
            let actual =
                Parse.list Parse.int
                |> Parser.parseBytes (String.asBytes "[ 1, /* two */ 2, ]")
                |> Expect.wantOk $"Expected %s{nameof Parser.parseBytes} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing invalid JSON`` () =
            let expected = "'i' is an invalid start of a value. LineNumber: 0 | BytePositionInLine: 0."
            let actual =
                Parse.int
                |> Parser.parseBytes (String.asBytes "invalid")
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when parsing a null byte array`` () =
            let expected = "The input does not contain any JSON tokens. Expected the input to start with a valid JSON token, when isFinalBlock is true. LineNumber: 0 | BytePositionInLine: 0."
            let actual =
                Parse.int
                |> Parser.parseBytes null
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when parsing an empty string`` () =
            let expected = "The input does not contain any JSON tokens. Expected the input to start with a valid JSON token, when isFinalBlock is true. LineNumber: 0 | BytePositionInLine: 0."
            let actual =
                Parse.int
                |> Parser.parseBytes (String.asBytes String.Empty)
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when parsing JSON that is not allowed`` () =
            let expected = "The JSON array contains a trailing comma at the end which is not supported in this mode. Change the reader options. LineNumber: 0 | BytePositionInLine: 11."
            let actual =
                Parse.list Parse.int
                |> Parser.parseBytesWith (String.asBytes "[ 1, 2, 3, ]") noTrailingCommas
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when a string is not UTF-8`` () =
            let expected = "Cannot transcode invalid UTF-8 JSON text to UTF-16 string."
            let actual =
                Parse.string
                |> Parser.parseBytes TestData.latin1Bytes
            Expect.invalidJson expected actual

    module ParseMemory =

        [<Fact>]
        let ``Should parse JSON`` () =
            let expected = 1
            let actual =
                Parse.int
                |> Parser.parseMemory (ReadOnlyMemory.ofString "1")
                |> Expect.wantOk $"Expected %s{nameof Parser.parseMemory} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should allow trailing commas and comments by default`` () =
            let expected = [ 1; 2 ]
            let actual =
                Parse.list Parse.int
                |> Parser.parseMemory (ReadOnlyMemory.ofString "[ 1, /* two */ 2, ]")
                |> Expect.wantOk $"Expected %s{nameof Parser.parseMemory} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing invalid JSON`` () =
            let expected = "'i' is an invalid start of a value. LineNumber: 0 | BytePositionInLine: 0."
            let actual =
                Parse.int
                |> Parser.parseMemory (ReadOnlyMemory.ofString "invalid")
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when parsing an empty string`` () =
            let expected = "The input does not contain any JSON tokens. Expected the input to start with a valid JSON token, when isFinalBlock is true. LineNumber: 0 | BytePositionInLine: 0."
            let actual =
                Parse.int
                |> Parser.parseMemory (ReadOnlyMemory.ofString String.Empty)
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when parsing JSON that is not allowed`` () =
            let expected = "The JSON array contains a trailing comma at the end which is not supported in this mode. Change the reader options. LineNumber: 0 | BytePositionInLine: 11."
            let actual =
                Parse.list Parse.int
                |> Parser.parseMemoryWith (ReadOnlyMemory.ofString "[ 1, 2, 3, ]") noTrailingCommas
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when a string is not UTF-8`` () =
            let expected = "Cannot transcode invalid UTF-8 JSON text to UTF-16 string."
            let actual =
                Parse.string
                |> Parser.parseMemory (ReadOnlyMemory.ofBytes TestData.latin1Bytes)
            Expect.invalidJson expected actual

    module ParseSequence =

        [<Fact>]
        let ``Should parse JSON`` () =
            let expected = 1
            let actual =
                Parse.int
                |> Parser.parseSequence (ReadOnlySequence.ofString "1")
                |> Expect.wantOk $"Expected %s{nameof Parser.parseSequence} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should allow trailing commas and comments by default`` () =
            let expected = [ 1; 2 ]
            let actual =
                Parse.list Parse.int
                |> Parser.parseSequence (ReadOnlySequence.ofString "[ 1, /* two */ 2, ]")
                |> Expect.wantOk $"Expected %s{nameof Parser.parseSequence} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing invalid JSON`` () =
            let expected = "'i' is an invalid start of a value. LineNumber: 0 | BytePositionInLine: 0."
            let actual =
                Parse.int
                |> Parser.parseSequence (ReadOnlySequence.ofString "invalid")
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when parsing an empty string`` () =
            let expected = "The input does not contain any JSON tokens. Expected the input to start with a valid JSON token, when isFinalBlock is true. LineNumber: 0 | BytePositionInLine: 0."
            let actual =
                Parse.int
                |> Parser.parseSequence (ReadOnlySequence.ofString String.Empty)
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when parsing JSON that is not allowed`` () =
            let expected = "The JSON array contains a trailing comma at the end which is not supported in this mode. Change the reader options. LineNumber: 0 | BytePositionInLine: 11."
            let actual =
                Parse.list Parse.int
                |> Parser.parseSequenceWith (ReadOnlySequence.ofString "[ 1, 2, 3, ]") noTrailingCommas
            Expect.invalidJson expected actual

        [<Fact>]
        let ``Should fail when a string is not UTF-8`` () =
            let expected = "Cannot transcode invalid UTF-8 JSON text to UTF-16 string."
            let actual =
                Parse.string
                |> Parser.parseSequence (ReadOnlySequence.ofBytes TestData.latin1Bytes)
            Expect.invalidJson expected actual