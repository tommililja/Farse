namespace Farse.Tests

#nowarn 3391

open System
open System.Buffers
open System.Globalization
open System.IO
open System.Numerics
open System.Text.Json
open System.Text.Json.Nodes
open System.Threading
open Expecto.Flip
open Xunit
open Farse

module JsonTests =

    [<Fact>]
    let ``Should sort properties in ascending order`` () =
        Json.example
        |> Json.sort
        |> Json.asString Indented
        |> Expect.string

    [<Fact>]
    let ``Should be equal after properties are sorted`` () =
        let a = JObj [ "a", JNum 1; "b", JNum 2 ]
        let b = JObj [ "b", JNum 2; "a", JNum 1 ]
        let equal = Json.equal a b
        Expect.isTrue "Expected values to be equal." equal

    [<Fact>]
    let ``Should not be equal after properties are sorted`` () =
        let a = JObj [ "a", JNum 1; "b", JNum 2 ]
        let b = JObj [ "b", JNum 1; "a", JNum 2 ]
        let equal = Json.equal a b
        Expect.isFalse "Expected values to not be equal." equal

    [<Fact>]
    let ``Should be equal when the last duplicate property matches`` () =
        let a = JObj [ "a", JNum 1; "a", JNum 2 ]
        let b = JObj [ "a", JNum 2 ]
        let equal = Json.equal a b
        Expect.isTrue "Expected values to be equal." equal

    [<Fact>]
    let ``Should not be equal when only an earlier duplicate property matches`` () =
        let a = JObj [ "a", JNum 1; "a", JNum 2 ]
        let b = JObj [ "a", JNum 1 ]
        let equal = Json.equal a b
        Expect.isFalse "Expected values to not be equal." equal

    [<Fact>]
    let ``Should be equal regardless of order when duplicate properties exist`` () =
        let a = JObj [ "a", JNum 1; "b", JNum 2; "b", JNum 2 ]
        let b = JObj [ "b", JNum 2; "a", JNum 1 ]
        let equal = Json.equal a b
        Expect.isTrue "Expected values to be equal." equal

    [<Fact>]
    let ``Should be equal when nested duplicate properties collapse`` () =
        let a = JArr [ JObj [ "a", JNum 1; "a", JNum 2 ] ]
        let b = JArr [ JObj [ "a", JNum 2 ] ]
        let equal = Json.equal a b
        Expect.isTrue "Expected values to be equal." equal

    [<Fact>]
    let ``Should treat JStr null as JNil`` () =
        let a = JArr [ JStr null ]
        let b = JArr [ JNil ]
        let equal = Json.equal a b
        Expect.isTrue "Expected values to be equal." equal

    [<Fact>]
    let ``Should not be equal and return a message`` () =
        let x =
            JObj [
                "same", JNum 2
                "changed", JNum 1
                "onlyInX", JStr "present"
                "nested",
                    JObj [
                        "same", JBit true
                        "changed", JBit true
                        "onlyInX", JStr "present"
                    ]
                "sameArray", JArr [ JNum 1; JNum 2 ]
                "sameLengthArray", JArr [ JObj [ "id", JNum 1; "role", JStr "Engineer" ]; JNum 2 ]
                "diffLengthArray", JArr [ JNum 1; JNum 2; JNum 3 ]
                "nullBoth", JNil
                "nullVsValue", JNil
            ]

        let y =
            JObj [
                "same", JNum 1
                "changed", JNum 2
                "onlyInB", JStr "present"
                "nested",
                    JObj [
                        "same", JBit true
                        "changed", JBit false
                        "onlyInY", JStr "present"
                    ]
                "sameArray", JArr [ JNum 1; JNum 2 ]
                "sameLengthArray", JArr [ JObj [ "id", JNum 1; "role", JStr "Manager" ]; JNum 2 ]
                "diffLengthArray", JArr [ JNum 1; JNum 2 ]
                "nullBoth", JNil
                "nullVsValue", JStr "now a string"
            ]

        Json.diff x y
        |> Expect.wantSome $"Expected %s{nameof Json.diff} to return a message."
        |> Expect.string

    [<Fact>]
    let ``Should be equal when object keys are in a different order`` () =
        let x =
            JObj [
                "id", JNum 1
                "name", JStr "Alice"
                "active", JBit true
                "nested",
                    JObj [
                        "x", JNum 1
                        "y", JNum 2
                    ]
                "tags", JArr [ JStr "a"; JStr "b" ]
            ]

        let y =
            JObj [
                "tags", JArr [ JStr "a"; JStr "b" ]
                "nested",
                    JObj [
                        "y", JNum 2
                        "x", JNum 1
                    ]
                "active", JBit true
                "id", JNum 1
                "name", JStr "Alice"
            ]

        Json.diff x y
        |> Expect.isNone Msg.none

    [<Fact>]
    let ``Should be equal when object keys are in a different order or duplicated`` () =
        let x =
            JObj [
                "id", JNum 0
                "name", JStr "Alice"
                "active", JBit true
                "nested",
                    JObj [
                        "x", JNum 9
                        "x", JNum 1
                        "y", JNum 2
                    ]
                "tags", JArr [ JStr "a"; JStr "b" ]
                "id", JNum 1
            ]

        let y =
            JObj [
                "tags", JArr [ JStr "a"; JStr "b" ]
                "nested",
                    JObj [
                        "y", JNum 2
                        "x", JNum 1
                    ]
                "active", JBit true
                "id", JNum 1
                "name", JStr "Alice"
            ]

        Json.diff x y
        |> Expect.isNone Msg.none

        Json.equal x y
        |> Expect.isTrue "Expected values to be equal."

    [<Theory>]
    [<InlineData("1", "1.0")>]
    [<InlineData("100", "1e2")>]
    [<InlineData("0.1", "1e-1")>]
    [<InlineData("-1.50", "-15E-1")>]
    [<InlineData("-0", "0")>]
    [<InlineData("1e400", "10e399")>]
    [<InlineData("""{"a":1,"b":[2.0]}""", """{"b":[2],"a":1.00}""")>]
    let ``Should be equal when numbers have the same value`` (a:string, b:string) =
        let a = Json.fromString a |> Expect.wantOk "Expected valid JSON."
        let b = Json.fromString b |> Expect.wantOk "Expected valid JSON."
        Expect.isTrue "Expected values to be equal." (Json.equal a b)
        Expect.isNone "Expected no diff." (Json.diff a b)

    [<Theory>]
    [<InlineData("1", "-1")>]
    [<InlineData("10", "1")>]
    [<InlineData("0.1", "0.01")>]
    [<InlineData("12345678901234567891", "12345678901234567890")>]
    let ``Should not be equal when numbers have different values`` (a:string, b:string) =
        let a = Json.fromString a |> Expect.wantOk "Expected valid JSON."
        let b = Json.fromString b |> Expect.wantOk "Expected valid JSON."
        Expect.isFalse "Expected values to not be equal." (Json.equal a b)
        Expect.isSome "Expected a diff." (Json.diff a b)

    [<Fact>]
    let ``Should escape strings in diff message`` () =
        let x = JObj [ "a", JStr "quote \" and\nnewline" ]
        let y = JObj [ "a", JStr "other" ]
        Json.diff x y
        |> Expect.wantSome $"Expected %s{nameof Json.diff} to return a message."
        |> Expect.string

    [<Fact>]
    let ``Should treat JNil as JNull with no diff`` () =
        let x = JArr [ JStr null ]
        let y = JArr [ JNil ]
        Json.diff x y
        |> Expect.isNone Msg.none

    [<Fact>]
    let ``Should create Json from JsonElement`` () =
        let expected = Json.asString Indented Json.example
        let actual =
            JsonElement.parse expected
            |> Json.fromElement
            |> Json.asString Indented
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should create Json from string`` () =
        let expected = Json.asString Indented Json.example
        let actual =
            Json.fromString expected
            |> Expect.wantOk $"Expected %s{nameof Json.fromString} to succeed."
            |> Json.asString Indented
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should fail to create Json from string when JSON is invalid``() =
        "invalid"
        |> Json.fromString
        |> Expect.isError $"Expected %s{nameof Json.fromString} to fail."

    [<Fact>]
    let ``Should fail to create Json from string when JSON is null``() =
        null
        |> Json.fromString
        |> Expect.isError $"Expected %s{nameof Json.fromString} to fail."

    [<Fact>]
    let ``Should fail to create Json from string when JSON is empty``() =
        String.Empty
        |> Json.fromString
        |> Expect.isError $"Expected %s{nameof Json.fromString} to fail."

    [<Fact>]
    let ``Should create Json from stream async`` () =
        task {
            let expected = Json.asString Indented Json.example
            let! actual =
                expected
                |> MemoryStream.ofString
                |> Json.fromStreamAsync CancellationToken.None
                |> Task.map (
                    Expect.wantOk $"Expected %s{nameof Json.fromStreamAsync} to succeed."
                    >> Json.asString Indented
                )
            Expect.equal Msg.none expected actual
        }

    [<Fact>]
    let ``Should fail to create Json from stream async when JSON is invalid`` () =
        "invalid"
        |> MemoryStream.ofString
        |> Json.fromStreamAsync CancellationToken.None
        |> Task.map (Expect.isError $"Expected %s{nameof Json.fromStreamAsync} to fail.")

    [<Fact>]
    let ``Should fail to create Json from stream async when a string is not UTF-8`` () =
        new MemoryStream(Bytes.latin1)
        |> Json.fromStreamAsync CancellationToken.None
        |> Task.map (Expect.isError $"Expected %s{nameof Json.fromStreamAsync} to fail.")

    [<Fact>]
    let ``Should fail to create Json from stream async when JSON is empty`` () =
        String.Empty
        |> MemoryStream.ofString
        |> Json.fromStreamAsync CancellationToken.None
        |> Task.map (Expect.isError $"Expected %s{nameof Json.fromStreamAsync} to fail.")

    [<Fact>]
    let ``Should create Json from bytes``() =
        let expected = Json.asString Indented Json.example
        let actual =
            expected
            |> String.asBytes
            |> Json.fromBytes
            |> Expect.wantOk $"Expected %s{nameof Json.fromBytes} to succeed."
            |> Json.asString Indented
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should fail to create Json from bytes when JSON is invalid``() =
        "invalid"
        |> String.asBytes
        |> Json.fromBytes
        |> Expect.isError $"Expected %s{nameof Json.fromBytes} to fail."

    [<Fact>]
    let ``Should fail to create Json from bytes when a string is not UTF-8`` () =
        Bytes.latin1
        |> Json.fromBytes
        |> Expect.isError $"Expected %s{nameof Json.fromBytes} to fail."

    [<Fact>]
    let ``Should create Json from memory``() =
        let expected = Json.asString Indented Json.example
        let actual =
            expected
            |> ReadOnlyMemory.ofString
            |> Json.fromMemory
            |> Expect.wantOk $"Expected %s{nameof Json.fromMemory} to succeed."
            |> Json.asString Indented
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should fail to create Json from memory when JSON is invalid``() =
        "invalid"
        |> ReadOnlyMemory.ofString
        |> Json.fromMemory
        |> Expect.isError $"Expected %s{nameof Json.fromMemory} to fail."

    [<Fact>]
    let ``Should fail to create Json from memory when a string is not UTF-8`` () =
        ReadOnlyMemory<byte>(Bytes.latin1)
        |> Json.fromMemory
        |> Expect.isError $"Expected %s{nameof Json.fromMemory} to fail."

    [<Fact>]
    let ``Should create Json from a sequence``() =
        let expected = Json.asString Indented Json.example
        let actual =
            expected
            |> ReadOnlySequence.ofString
            |> Json.fromSequence
            |> Expect.wantOk $"Expected %s{nameof Json.fromSequence} to succeed."
            |> Json.asString Indented
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should fail to create Json from sequence when JSON is invalid``() =
        "invalid"
        |> ReadOnlySequence.ofString
        |> Json.fromSequence
        |> Expect.isError $"Expected %s{nameof Json.fromSequence} to fail."

    [<Fact>]
    let ``Should fail to create Json from sequence when a string is not UTF-8`` () =
        ReadOnlySequence<byte>(Bytes.latin1)
        |> Json.fromSequence
        |> Expect.isError $"Expected %s{nameof Json.fromSequence} to fail."

    [<Fact>]
    let ``Should convert Json to JsonNode`` () =
        let expected =
            Json.example
            |> Json.asString Indented
            |> JsonNode.Parse
        let actual =
            Json.example
            |> Json.asJsonNode
        Expect.isTrue Msg.none (JsonNode.DeepEquals(expected, actual))

    [<Fact>]
    let ``Should convert Json to JsonElement`` () =
        let expected =
            Json.example
            |> Json.asString Indented
            |> JsonElement.parse
        let actual =
            Json.example
            |> Json.asJsonElement
        Expect.isTrue Msg.none (JsonElement.DeepEquals(expected, actual))

    [<Fact>]
    let ``Should convert Json to JsonDocument`` () =
        let expected =
            Json.example
            |> Json.asString Indented
            |> JsonDocument.Parse
        use actual =
            Json.example
            |> Json.asJsonDocument
        Expect.isTrue Msg.none (JsonElement.DeepEquals(expected.RootElement, actual.RootElement))

    [<Fact>]
    let ``Should convert Json to indented JSON string`` () =
        Json.example
        |> Json.asString Indented
        |> Expect.string

    [<Fact>]
    let ``Should convert Json to indented JSON string with numbers`` () =
        JNum.array id [ 1; 2; 3; 4; 5 ]
        |> Json.asString Indented
        |> Expect.string

    [<Fact>]
    let ``Should convert Json to custom JSON string`` () =
        let options =
            JsonWriterOptions(
                Indented = true,
                IndentSize = 1,
                IndentCharacter = char 9
            )
            |> Custom

        Json.example
        |> Json.asString options
        |> Expect.string

    [<Fact>]
    let ``Should convert Json to raw JSON string`` () =
        Json.example
        |> Json.asString Raw
        |> Expect.string

    [<Fact>]
    let ``Should write Json as string to writer`` () =
        task {
            let stream = new MemoryStream()
            use writer = new Utf8JsonWriter(stream)
            Json.writeTo writer Json.example
            do! writer.FlushAsync()
            let expected = Json.asString Raw Json.example
            let actual = stream.ToArray() |> String.ofBytes
            Expect.equal Msg.none expected actual
        }

    [<Fact>]
    let ``Should convert Json to bytes`` () =
        let expected = Json.asString Indented Json.example
        let actual = Json.asBytes Indented Json.example |> String.ofBytes
        Expect.equal Msg.none expected actual

    module JStr =

        [<Fact>]
        let ``Should create string`` () =
            JStr "string"
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create empty string`` () =
            JStr.empty
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create string from number`` () =
            JStr.number<int> 5
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create string when Some`` () =
            JStr.option id (Some "1")
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create null when None`` () =
            JStr.option id None
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create string array`` () =
            JStr.array id [ "1"; "2"; "3" ]
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create string singleton`` () =
            JStr.single id "1"
            |> Json.asString Indented
            |> Expect.string

    module JNum =

        [<Fact>]
        let ``Should create number`` () =
            JNum 5
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create number explicit`` () =
            JNum.number<int> 5
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create nan number as zero`` () =
            JNum nan
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create infinite number as zero`` () =
            JNum infinity
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create nan number as zero explicit`` () =
            JNum.number<float> nan
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create infinite number as zero explicit`` () =
            JNum.number<float> infinity
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create number with zero`` () =
            JNum.zero
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create number when Some`` () =
            JNum.option<int, int> id (Some 1)
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create null when None`` () =
            JNum.option<int, int> id None
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create number array`` () =
            JNum.array<int, int> id [ 1; 2; 3 ]
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create number singleton`` () =
            JNum.single<int, int> id 1
            |> Json.asString Indented
            |> Expect.string

    [<Fact>]
    let ``Should format numbers correctly when converting to string`` () =
        [
            JNum Int16.MaxValue, "32767"
            JNum Int32.MaxValue, "2147483647"
            JNum Int64.MaxValue, "9223372036854775807"
            JNum Int16.MinValue, "-32768"
            JNum Int32.MinValue, "-2147483648"
            JNum Int64.MinValue, "-9223372036854775808"
            JNum UInt16.MaxValue, "65535"
            JNum UInt32.MaxValue, "4294967295"
            JNum UInt64.MaxValue, "18446744073709551615"
            JNum Int128.MaxValue, "170141183460469231731687303715884105727"
            JNum Int128.MinValue, "-170141183460469231731687303715884105728"
            JNum Byte.MaxValue, "255"
            JNum SByte.MaxValue, "127"
            JNum Single.MaxValue, "3.4028235E+38"
            JNum Single.MinValue, "-3.4028235E+38"
            JNum Double.MaxValue, "1.7976931348623157E+308"
            JNum Double.MinValue, "-1.7976931348623157E+308"
            JNum Half.MinValue, "-65500"
            JNum Half.MaxValue, "65500"
            JNum Decimal.MaxValue, "79228162514264337593543950335"
            JNum Decimal.MinValue, "-79228162514264337593543950335"
            JNum (Decimal.Parse("12345678900.12345678900", CultureInfo.InvariantCulture)), "12345678900.12345678900"
            JNum (BigInteger.Parse("99999999999999999999999999999")), "99999999999999999999999999999"
            JNum (BigInteger.Parse("-99999999999999999999999999999")), "-99999999999999999999999999999"
            JNum UInt128.MaxValue, "340282366920938463463374607431768211455"
            JNum 0.1, "0.1"
            JNum 0.3f, "0.3"
            JNum 1e21, "1E+21"
            JNum Double.Epsilon, "5E-324"
            JNum 0.0, "0"
            JNum -0.0, "-0"
            JNum Double.NaN, "0"
            JNum Double.PositiveInfinity, "0"
            JNum Double.NegativeInfinity, "0"
            JNum Single.NaN, "0"
            JNum Half.PositiveInfinity, "0"
        ]
        |> List.iter (fun (json, expected) ->
            let actual = Json.asString Raw json
            Expect.equal Msg.none expected actual
        )

    [<Fact>]
    let ``Should round-trip float numbers`` () =
        let roundTrip (x:float) =
            let actual = Json.asString Raw (JNum x)
            Expect.equal Msg.none x (Double.Parse(actual, CultureInfo.InvariantCulture))

        [ 0.1; 0.3; 1e21; Double.MaxValue; Double.MinValue; Double.Epsilon; -0.0 ]
        |> List.iter roundTrip

    [<Fact>]
    let ``Should round-trip float32 numbers`` () =
        let roundTrip (x:float32) =
            let actual = Json.asString Raw (JNum x)
            Expect.equal Msg.none x (Single.Parse(actual, CultureInfo.InvariantCulture))

        [ 0.1f; 0.3f; 1e21f; Single.MaxValue; Single.MinValue; Single.Epsilon; -0.0f ]
        |> List.iter roundTrip

    [<Fact>]
    let ``Should round-trip half numbers`` () =
        let roundTrip (x:Half) =
            let actual = Json.asString Raw (JNum x)
            Expect.equal Msg.none x (Half.Parse(actual, CultureInfo.InvariantCulture))

        [ Half.MinValue; Half.MaxValue; Half.Epsilon; Half.Parse("0.1", CultureInfo.InvariantCulture) ]
        |> List.iter roundTrip

    [<Fact>]
    let ``Should convert JNum to a number node`` () =
        let actual = Json.asJsonNode (JNum 1.5) |> _.GetValueKind()
        let expected = JsonValueKind.Number
        Expect.equal "Expected a number." expected actual

    module JBit =

        [<Fact>]
        let ``Should create bool`` () =
            JBit true
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create bool when Some`` () =
            JBit.option id (Some true)
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create null when None`` () =
            JBit.option id None
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create bool array`` () =
            JBit.array id [ true; false; true ]
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create bool singleton`` () =
            JBit.single id true
            |> Json.asString Indented
            |> Expect.string

    module JObj =

        [<Fact>]
        let ``Should create object`` () =
            JObj [ "1", JNum 1; "2", JNum 2; "3", JNum 3 ]
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create empty object`` () =
            JObj.empty
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create object from value`` () =
            JObj.from (fun x -> [ "value", JNum x ]) 1
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create object when Some`` () =
            JObj.option (fun x -> [ "value", JNum x ]) (Some 1)
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create null when None`` () =
            JObj.option id None
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create object array`` () =
            JObj.array (fun x -> [ "value", JNum x ]) [ 1; 2; 3 ]
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create object singleton`` () =
            JObj.single (fun (n, v) -> [ n, JNum v ]) ("value", 1)
            |> Json.asString Indented
            |> Expect.string

    module JArr =

        [<Fact>]
        let ``Should create array`` () =
            JArr [ JNum 1; JNum 2; JNum 3 ]
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create empty array`` () =
            JArr.empty
            |> Json.asString Indented
            |> Expect.string

        [<Fact>]
        let ``Should create array from value`` () =
            JArr.from (fun x -> JNum x) [ 1; 2; 3 ]
            |> Json.asString Indented
            |> Expect.string

    module JNil =

        [<Fact>]
        let ``Should create null`` () =
            JNil
            |> Json.asString Indented
            |> Expect.string