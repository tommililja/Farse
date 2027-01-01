namespace Farse.Tests

#nowarn 3391

open System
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
        let expected =
            """
                {
                    "age": null,
                    "email": "alice@domain.com",
                    "id": "c8eae96a-025d-4bc9-88f8-f204e95f2883",
                    "name": "Alice",
                    "profiles": [
                        "01458283-b6e3-4ae7-ae54-a68eb587cdc0",
                        "927eb20f-cd62-470c-aafc-c3ce6b9248b0",
                        "bf00d1e2-ee53-4969-9507-86bed7e96432"
                    ],
                    "subscription": {
                        "isCanceled": false,
                        "plan": "pro",
                        "renewsAt": "2026-12-25T10:30:00Z"
                    },
                    "tags": [
                        "beta",
                        "verified"
                    ]
                }
            """
        let actual =
            TestData.json
            |> Json.sort
            |> Json.asString Indented
        Expect.stringEqual expected actual

    [<Fact>]
    let ``Should be equal after properties are sorted`` () =
        let a = JObj [ "a", JNum 1; "b", JNum 2 ]
        let b = JObj [ "b", JNum 2; "a", JNum 1 ]
        let actual = Json.equal a b
        Expect.isTrue "Expected values to be equal." actual

    [<Fact>]
    let ``Should not be equal when values differ`` () =
        let a = JObj [ "a", JNum 1; "b", JNum 2 ]
        let b = JObj [ "b", JNum 1; "a", JNum 2 ]
        let actual = Json.equal a b
        Expect.isFalse "Expected values to not be equal." actual

    [<Fact>]
    let ``Should be equal when the last duplicate property matches`` () =
        let a = JObj [ "a", JNum 1; "a", JNum 2 ]
        let b = JObj [ "a", JNum 2 ]
        let actual = Json.equal a b
        Expect.isTrue "Expected values to be equal." actual

    [<Fact>]
    let ``Should not be equal when only an earlier duplicate property matches`` () =
        let a = JObj [ "a", JNum 1; "a", JNum 2 ]
        let b = JObj [ "a", JNum 1 ]
        let actual = Json.equal a b
        Expect.isFalse "Expected values to not be equal." actual

    [<Fact>]
    let ``Should be equal regardless of order when duplicate properties exist`` () =
        let a = JObj [ "a", JNum 1; "b", JNum 2; "b", JNum 2 ]
        let b = JObj [ "b", JNum 2; "a", JNum 1 ]
        let actual = Json.equal a b
        Expect.isTrue "Expected values to be equal." actual

    [<Fact>]
    let ``Should be equal when nested duplicate properties collapse`` () =
        let a = JArr [ JObj [ "a", JNum 1; "a", JNum 2 ] ]
        let b = JArr [ JObj [ "a", JNum 2 ] ]
        let actual = Json.equal a b
        Expect.isTrue "Expected values to be equal." actual

    [<Fact>]
    let ``Should treat JStr null as JNil`` () =
        let a = JArr [ JStr null ]
        let b = JArr [ JNil ]
        let actual = Json.equal a b
        Expect.isTrue "Expected values to be equal." actual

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
                "onlyInY", JStr "present"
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

        let expected =
            """
                Diff yielded 10 difference[s].

                  $.onlyInX
                    x: "present"
                    y: <missing>

                  $.onlyInY
                    x: <missing>
                    y: "present"

                  $.changed
                    x: 1
                    y: 2

                  $.diffLengthArray
                    x:
                      [
                          1,
                          2,
                          3
                      ]
                    y:
                      [
                          1,
                          2
                      ]

                  $.nested.onlyInX
                    x: "present"
                    y: <missing>

                  $.nested.onlyInY
                    x: <missing>
                    y: "present"

                  $.nested.changed
                    x: true
                    y: false

                  $.nullVsValue
                    x: null
                    y: "now a string"

                  $.same
                    x: 2
                    y: 1

                  $.sameLengthArray[0].role
                    x: "Engineer"
                    y: "Manager"
            """
        let actual =
            Json.diff x y
            |> Expect.wantSome $"Expected %s{nameof Json.diff} to return a message."
        Expect.stringEqual expected actual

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

        let actual = Json.diff x y
        Expect.isNone Msg.none actual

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

        let expected = None, true
        let actual = Json.diff x y, Json.equal x y
        Expect.equal Msg.none expected actual

    [<Theory>]
    [<InlineData("1", "1.0")>]
    [<InlineData("100", "1e2")>]
    [<InlineData("0.1", "1e-1")>]
    [<InlineData("-1.50", "-15E-1")>]
    [<InlineData("-0", "0")>]
    [<InlineData("1e400", "10e399")>]
    [<InlineData("""{"a":1,"b":[2.0]}""", """{"b":[2],"a":1.00}""")>]
    let ``Should be equal when numbers have the same value`` (a:string, b:string) =
        let a =
            Json.fromString a
            |> Expect.wantOk "Expected valid JSON."
        let b =
            Json.fromString b
            |> Expect.wantOk "Expected valid JSON."
        let expected = true, None
        let actual = Json.equal a b, Json.diff a b
        Expect.equal Msg.none expected actual

    [<Theory>]
    [<InlineData("1", "-1")>]
    [<InlineData("10", "1")>]
    [<InlineData("0.1", "0.01")>]
    [<InlineData("12345678901234567891", "12345678901234567890")>]
    let ``Should not be equal when numbers have different values`` (a:string, b:string) =
        let a =
            Json.fromString a
            |> Expect.wantOk "Expected valid JSON."
        let b =
            Json.fromString b
            |> Expect.wantOk "Expected valid JSON."
        let expected = false, true
        let actual = Json.equal a b, Option.isSome (Json.diff a b)
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should escape strings in diff message`` () =
        let x = JObj [ "a", JStr "quote \" and\nnewline" ]
        let y = JObj [ "a", JStr "other" ]
        let expected =
            """
                Diff yielded 1 difference[s].

                  $.a
                    x: "quote \" and\nnewline"
                    y: "other"
            """
        let actual =
            Json.diff x y
            |> Expect.wantSome $"Expected %s{nameof Json.diff} to return a message."
        Expect.stringEqual expected actual

    [<Fact>]
    let ``Should treat JStr null as JNil with no diff`` () =
        let x = JArr [ JStr null ]
        let y = JArr [ JNil ]
        let actual = Json.diff x y
        Expect.isNone Msg.none actual

    [<Fact>]
    let ``Should create Json from JsonElement`` () =
        let expected =
            TestData.json
            |> Json.asString Indented
        let actual =
            expected
            |> JsonElement.parse
            |> Json.fromElement
            |> Json.asString Indented
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should create Json from string`` () =
        let expected =
            TestData.json
            |> Json.asString Indented
        let actual =
            expected
            |> Json.fromString
            |> Expect.wantOk $"Expected %s{nameof Json.fromString} to succeed."
            |> Json.asString Indented
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should fail to create Json from string when JSON is invalid`` () =
        let actual =
            "invalid"
            |> Json.fromString
        Expect.isError $"Expected %s{nameof Json.fromString} to fail." actual

    [<Fact>]
    let ``Should fail to create Json from string when JSON is null`` () =
        let actual =
            null
            |> Json.fromString
        Expect.isError $"Expected %s{nameof Json.fromString} to fail." actual

    [<Fact>]
    let ``Should fail to create Json from string when JSON is empty`` () =
        let actual =
            String.Empty
            |> Json.fromString
        Expect.isError $"Expected %s{nameof Json.fromString} to fail." actual

    [<Fact>]
    let ``Should create Json from stream async`` () =
        task {
            let expected =
                TestData.json
                |> Json.asString Indented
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
        task {
            let! actual =
                "invalid"
                |> MemoryStream.ofString
                |> Json.fromStreamAsync CancellationToken.None
            Expect.isError $"Expected %s{nameof Json.fromStreamAsync} to fail." actual
        }

    [<Fact>]
    let ``Should fail to create Json from stream async when a string is not UTF-8`` () =
        task {
            let! actual =
                TestData.latin1Bytes
                |> MemoryStream.ofBytes
                |> Json.fromStreamAsync CancellationToken.None
            Expect.isError $"Expected %s{nameof Json.fromStreamAsync} to fail." actual
        }

    [<Fact>]
    let ``Should fail to create Json from stream async when JSON is empty`` () =
        task {
            let! actual =
                String.Empty
                |> MemoryStream.ofString
                |> Json.fromStreamAsync CancellationToken.None
            Expect.isError $"Expected %s{nameof Json.fromStreamAsync} to fail." actual
        }

    [<Fact>]
    let ``Should create Json from bytes`` () =
        let expected =
            TestData.json
            |> Json.asString Indented
        let actual =
            expected
            |> String.asBytes
            |> Json.fromBytes
            |> Expect.wantOk $"Expected %s{nameof Json.fromBytes} to succeed."
            |> Json.asString Indented
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should fail to create Json from bytes when JSON is invalid`` () =
        let actual =
            "invalid"
            |> String.asBytes
            |> Json.fromBytes
        Expect.isError $"Expected %s{nameof Json.fromBytes} to fail." actual

    [<Fact>]
    let ``Should fail to create Json from bytes when JSON is empty`` () =
        let actual =
            Array.empty
            |> Json.fromBytes
        Expect.isError $"Expected %s{nameof Json.fromBytes} to fail." actual

    [<Fact>]
    let ``Should fail to create Json from bytes when a string is not UTF-8`` () =
        let actual =
            TestData.latin1Bytes
            |> Json.fromBytes
        Expect.isError $"Expected %s{nameof Json.fromBytes} to fail." actual

    [<Fact>]
    let ``Should create Json from memory`` () =
        let expected =
            TestData.json
            |> Json.asString Indented
        let actual =
            expected
            |> ReadOnlyMemory.ofString
            |> Json.fromMemory
            |> Expect.wantOk $"Expected %s{nameof Json.fromMemory} to succeed."
            |> Json.asString Indented
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should fail to create Json from memory when JSON is invalid`` () =
        let actual =
            "invalid"
            |> ReadOnlyMemory.ofString
            |> Json.fromMemory
        Expect.isError $"Expected %s{nameof Json.fromMemory} to fail." actual

    [<Fact>]
    let ``Should fail to create Json from memory when JSON is empty`` () =
        let actual =
            String.Empty
            |> ReadOnlyMemory.ofString
            |> Json.fromMemory
        Expect.isError $"Expected %s{nameof Json.fromMemory} to fail." actual

    [<Fact>]
    let ``Should fail to create Json from memory when a string is not UTF-8`` () =
        let actual =
            TestData.latin1Bytes
            |> ReadOnlyMemory.ofBytes
            |> Json.fromMemory
        Expect.isError $"Expected %s{nameof Json.fromMemory} to fail." actual

    [<Fact>]
    let ``Should create Json from a sequence`` () =
        let expected =
            TestData.json
            |> Json.asString Indented
        let actual =
            expected
            |> ReadOnlySequence.ofString
            |> Json.fromSequence
            |> Expect.wantOk $"Expected %s{nameof Json.fromSequence} to succeed."
            |> Json.asString Indented
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should fail to create Json from sequence when JSON is invalid`` () =
        let actual =
            "invalid"
            |> ReadOnlySequence.ofString
            |> Json.fromSequence
        Expect.isError $"Expected %s{nameof Json.fromSequence} to fail." actual

    [<Fact>]
    let ``Should fail to create Json from sequence when JSON is empty`` () =
        let actual =
            String.Empty
            |> ReadOnlySequence.ofString
            |> Json.fromSequence
        Expect.isError $"Expected %s{nameof Json.fromSequence} to fail." actual

    [<Fact>]
    let ``Should fail to create Json from sequence when a string is not UTF-8`` () =
        let actual =
            TestData.latin1Bytes
            |> ReadOnlySequence.ofBytes
            |> Json.fromSequence
        Expect.isError $"Expected %s{nameof Json.fromSequence} to fail." actual

    [<Fact>]
    let ``Should convert Json to JsonNode`` () =
        let expected =
            TestData.json
            |> Json.asString Indented
            |> JsonNode.Parse
        let actual =
            TestData.json
            |> Json.asJsonNode
        Expect.isTrue Msg.none (JsonNode.DeepEquals(expected, actual))

    [<Fact>]
    let ``Should convert Json to JsonElement`` () =
        let expected =
            TestData.json
            |> Json.asString Indented
            |> JsonElement.parse
        let actual =
            TestData.json
            |> Json.asJsonElement
        Expect.isTrue Msg.none (JsonElement.DeepEquals(expected, actual))

    [<Fact>]
    let ``Should convert Json to JsonDocument`` () =
        let expected =
            TestData.json
            |> Json.asString Indented
            |> JsonDocument.Parse
        use actual =
            TestData.json
            |> Json.asJsonDocument
        Expect.isTrue Msg.none (JsonElement.DeepEquals(expected.RootElement, actual.RootElement))

    [<Fact>]
    let ``Should convert Json to indented JSON string`` () =
        let expected =
            """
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
            """
        let actual =
            TestData.json
            |> Json.asString Indented
        Expect.stringEqual expected actual

    [<Fact>]
    let ``Should convert Json to indented JSON string with numbers`` () =
        let expected =
            """
                [
                    1,
                    2,
                    3,
                    4,
                    5
                ]
            """
        let actual =
            JNum.array id [ 1; 2; 3; 4; 5 ]
            |> Json.asString Indented
        Expect.stringEqual expected actual

    [<Fact>]
    let ``Should convert Json to custom JSON string`` () =
        let options =
            JsonWriterOptions(
                Indented = true,
                IndentSize = 1,
                IndentCharacter = char 9
            )
            |> Custom

        let expected =
            """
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
            """
        let actual =
            TestData.json
            |> Json.asString options
        Expect.stringEqual expected actual

    [<Fact>]
    let ``Should convert Json to raw JSON string`` () =
        let expected = """{"id":"c8eae96a-025d-4bc9-88f8-f204e95f2883","name":"Alice","age":null,"email":"alice@domain.com","profiles":["01458283-b6e3-4ae7-ae54-a68eb587cdc0","927eb20f-cd62-470c-aafc-c3ce6b9248b0","bf00d1e2-ee53-4969-9507-86bed7e96432"],"subscription":{"plan":"pro","isCanceled":false,"renewsAt":"2026-12-25T10:30:00Z"},"tags":["beta","verified"]}"""
        let actual =
            TestData.json
            |> Json.asString Raw
        Expect.stringEqual expected actual

    [<Fact>]
    let ``Should write Json as string to writer`` () =
        task {
            use stream = new MemoryStream()
            use writer = new Utf8JsonWriter(stream)
            Json.writeTo writer TestData.json
            do! writer.FlushAsync()
            let expected =
                TestData.json
                |> Json.asString Raw
            let actual =
                stream.ToArray()
                |> String.ofBytes
            Expect.equal Msg.none expected actual
        }

    [<Fact>]
    let ``Should convert Json to bytes`` () =
        let expected =
            TestData.json
            |> Json.asString Indented
        let actual =
            TestData.json
            |> Json.asBytes Indented
            |> String.ofBytes
        Expect.equal Msg.none expected actual

    module JStr =

        [<Fact>]
        let ``Should create string`` () =
            let expected =
                """
                    "string"
                """
            let actual =
                JStr "string"
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create empty string`` () =
            let expected =
                """
                    ""
                """
            let actual =
                JStr.empty
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create string from number`` () =
            let expected =
                """
                    "5"
                """
            let actual =
                JStr.number<int> 5
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create string when Some`` () =
            let expected =
                """
                    "1"
                """
            let actual =
                JStr.option id (Some "1")
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create null when None`` () =
            let expected = "null"
            let actual =
                JStr.option id None
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create string array`` () =
            let expected =
                """
                    [
                        "1",
                        "2",
                        "3"
                    ]
                """
            let actual =
                JStr.array id [ "1"; "2"; "3" ]
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create string singleton`` () =
            let expected =
                """
                    [
                        "1"
                    ]
                """
            let actual =
                JStr.single id "1"
                |> Json.asString Indented
            Expect.stringEqual expected actual

    module JNum =

        [<Fact>]
        let ``Should create number`` () =
            let expected = "5"
            let actual =
                JNum 5
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create number explicit`` () =
            let expected = "5"
            let actual =
                JNum.number<int> 5
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create nan number as zero`` () =
            let expected = "0"
            let actual =
                JNum nan
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create infinite number as zero`` () =
            let expected = "0"
            let actual =
                JNum infinity
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create nan number as zero explicit`` () =
            let expected = "0"
            let actual =
                JNum.number<float> nan
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create infinite number as zero explicit`` () =
            let expected = "0"
            let actual =
                JNum.number<float> infinity
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create number with zero`` () =
            let expected = "0"
            let actual =
                JNum.zero
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create number when Some`` () =
            let expected = "1"
            let actual =
                JNum.option<int, int> id (Some 1)
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create null when None`` () =
            let expected = "null"
            let actual =
                JNum.option<int, int> id None
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create number array`` () =
            let expected =
                """
                    [
                        1,
                        2,
                        3
                    ]
                """
            let actual =
                JNum.array<int, int> id [ 1; 2; 3 ]
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create number singleton`` () =
            let expected =
                """
                    [
                        1
                    ]
                """
            let actual =
                JNum.single<int, int> id 1
                |> Json.asString Indented
            Expect.stringEqual expected actual

    [<Fact>]
    let ``Should format numbers correctly when converting to string`` () =
        let values = [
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
        let expected =
            values
            |> List.map snd
        let actual =
            values
            |> List.map (fst >> Json.asString Raw)
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should round-trip float numbers`` () =
        let expected = [ 0.1; 0.3; 1e21; Double.MaxValue; Double.MinValue; Double.Epsilon; -0.0 ]
        let actual =
            expected
            |> List.map (fun x -> Double.Parse(Json.asString Raw (JNum x), CultureInfo.InvariantCulture))
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should round-trip float32 numbers`` () =
        let expected = [ 0.1f; 0.3f; 1e21f; Single.MaxValue; Single.MinValue; Single.Epsilon; -0.0f ]
        let actual =
            expected
            |> List.map (fun x -> Single.Parse(Json.asString Raw (JNum x), CultureInfo.InvariantCulture))
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should round-trip half numbers`` () =
        let expected = [ Half.MinValue; Half.MaxValue; Half.Epsilon; Half.Parse("0.1", CultureInfo.InvariantCulture) ]
        let actual =
            expected
            |> List.map (fun x -> Half.Parse(Json.asString Raw (JNum x), CultureInfo.InvariantCulture))
        Expect.equal Msg.none expected actual

    [<Fact>]
    let ``Should convert JNum to a number node`` () =
        let expected = JsonValueKind.Number
        let actual =
            JNum 1.5
            |> Json.asJsonNode
            |> _.GetValueKind()
        Expect.equal "Expected a number." expected actual

    module JBit =

        [<Fact>]
        let ``Should create bool`` () =
            let expected = "true"
            let actual =
                JBit true
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create bool when Some`` () =
            let expected = "true"
            let actual =
                JBit.option id (Some true)
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create null when None`` () =
            let expected = "null"
            let actual =
                JBit.option id None
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create bool array`` () =
            let expected =
                """
                    [
                        true,
                        false,
                        true
                    ]
                """
            let actual =
                JBit.array id [ true; false; true ]
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create bool singleton`` () =
            let expected =
                """
                    [
                        true
                    ]
                """
            let actual =
                JBit.single id true
                |> Json.asString Indented
            Expect.stringEqual expected actual

    module JObj =

        [<Fact>]
        let ``Should create object`` () =
            let expected =
                """
                    {
                        "1": 1,
                        "2": 2,
                        "3": 3
                    }
                """
            let actual =
                JObj [ "1", JNum 1; "2", JNum 2; "3", JNum 3 ]
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create empty object`` () =
            let expected = "{}"
            let actual =
                JObj.empty
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create object from value`` () =
            let expected =
                """
                    {
                        "value": 1
                    }
                """
            let actual =
                JObj.from (fun x -> [ "value", JNum x ]) 1
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create object when Some`` () =
            let expected =
                """
                    {
                        "value": 1
                    }
                """
            let actual =
                JObj.option (fun x -> [ "value", JNum x ]) (Some 1)
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create null when None`` () =
            let expected = "null"
            let actual =
                JObj.option id None
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create object array`` () =
            let expected =
                """
                    [
                        {
                            "value": 1
                        },
                        {
                            "value": 2
                        },
                        {
                            "value": 3
                        }
                    ]
                """
            let actual =
                JObj.array (fun x -> [ "value", JNum x ]) [ 1; 2; 3 ]
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create object singleton`` () =
            let expected =
                """
                    [
                        {
                            "value": 1
                        }
                    ]
                """
            let actual =
                JObj.single (fun (n, v) -> [ n, JNum v ]) ("value", 1)
                |> Json.asString Indented
            Expect.stringEqual expected actual

    module JArr =

        [<Fact>]
        let ``Should create array`` () =
            let expected =
                """
                    [
                        1,
                        2,
                        3
                    ]
                """
            let actual =
                JArr [ JNum 1; JNum 2; JNum 3 ]
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create empty array`` () =
            let expected = "[]"
            let actual =
                JArr.empty
                |> Json.asString Indented
            Expect.stringEqual expected actual

        [<Fact>]
        let ``Should create array from value`` () =
            let expected =
                """
                    [
                        1,
                        2,
                        3
                    ]
                """
            let actual =
                JArr.from JNum [ 1; 2; 3 ]
                |> Json.asString Indented
            Expect.stringEqual expected actual

    module JNil =

        [<Fact>]
        let ``Should create null`` () =
            let expected = "null"
            let actual =
                JNil
                |> Json.asString Indented
            Expect.stringEqual expected actual