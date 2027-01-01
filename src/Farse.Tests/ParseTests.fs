namespace Farse.Tests

open System
open System.Collections.Generic
open System.Globalization
open System.Net
open System.Net.Mail
open System.Numerics
open System.Text.Json
open System.Text.RegularExpressions
open Expecto.Flip
open Xunit
open Farse

module ParseTests =

    module Custom =

        [<Fact>]
        let ``Should parse element with custom parser`` () =
            let expected = 1
            let actual =
                Parse.custom (_.GetInt32() >> Ok) ExpectedKind.Number
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse with custom parser when ExpectedKind is Any`` () =
            let expected = 1
            let actual =
                Parse.custom (fun element ->
                    match element.TryGetInt32() with
                    | true, x -> Ok x
                    | _ -> Error "Invalid value."
                ) ExpectedKind.Any
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not the right kind`` () =
            let expected = [ "$", [], typeof<int>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.custom (fun element ->
                    match element.TryGetInt32() with
                    | true, x -> Ok x
                    | _ -> Error "Invalid value."
                ) ExpectedKind.Number
                |> Parser.parse "true"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<int>, "Invalid value.", Some "1.1" ]
            let actual =
                Parse.custom (fun element ->
                    match element.TryGetInt32() with
                    | true, x -> Ok x
                    | _ -> Error "Invalid value."
                ) ExpectedKind.Number
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when an exception is thrown`` () =
            let expected = [ "$", [], typeof<string>, "The requested operation requires an element of type 'String', but the target element has type 'Number'.", Some "1" ]
            let actual =
                Parse.custom (_.GetString() >> Ok) ExpectedKind.Number
                |> Parser.parse "1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should not catch OutOfMemoryException`` () =
            let parser:Parser<int> = Parse.custom (fun _ -> raise (OutOfMemoryException())) ExpectedKind.Number
            let actual () =
                parser
                |> Parser.parse "1"
                |> ignore
            Expect.throwsT<OutOfMemoryException> $"Expected %s{nameof Parse.custom} to throw." actual

    module Int =

        [<Fact>]
        let ``Should parse number as int`` () =
            let expected = Int32.MaxValue
            let actual =
                Parse.int
                |> Parser.parse "2147483647"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<int>, "Expected an int number.", Some "1.1" ]
            let actual =
                Parse.int
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<int>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.int
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Int16 =

        [<Fact>]
        let ``Should parse number as int16`` () =
            let expected = Int16.MaxValue
            let actual =
                Parse.int16
                |> Parser.parse "32767"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<int16>, "Expected an int16 number.", Some "1.1" ]
            let actual =
                Parse.int16
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<int16>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.int16
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Int64 =

        [<Fact>]
        let ``Should parse number as int64`` () =
            let expected = Int64.MaxValue
            let actual =
                Parse.int64
                |> Parser.parse "9223372036854775807"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<int64>, "Expected an int64 number.", Some "1.1" ]
            let actual =
                Parse.int64
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<int64>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.int64
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Int128 =

        [<Fact>]
        let ``Should parse number as int128`` () =
            let expected = Int128.MaxValue
            let actual =
                Parse.int128
                |> Parser.parse (string expected)
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<Int128>, "Expected an int128 number.", Some "1.1" ]
            let actual =
                Parse.int128
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value has a fractional part`` () =
            let expected = [ "$", [], typeof<Int128>, "Expected an int128 number.", Some "1.234" ]
            let actual =
                Parse.int128
                |> Parser.parse "1.234"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<Int128>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.int128
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module UInt16 =

        [<Fact>]
        let ``Should parse number as uint16`` () =
            let expected = UInt16.MaxValue
            let actual =
                Parse.uint16
                |> Parser.parse "65535"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<uint16>, "Expected a uint16 number.", Some "1.1" ]
            let actual =
                Parse.uint16
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<uint16>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.uint16
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module UInt32 =

        [<Fact>]
        let ``Should parse number as uint32`` () =
            let expected = UInt32.MaxValue
            let actual =
                Parse.uint32
                |> Parser.parse "4294967295"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<uint32>, "Expected a uint number.", Some "1.1" ]
            let actual =
                Parse.uint32
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<uint32>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.uint32
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module UInt64 =

        [<Fact>]
        let ``Should parse number as uint64`` () =
            let expected = UInt64.MaxValue
            let actual =
                Parse.uint64
                |> Parser.parse "18446744073709551615"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<uint64>, "Expected a uint64 number.", Some "1.1" ]
            let actual =
                Parse.uint64
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<uint64>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.uint64
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module UInt128 =

        [<Fact>]
        let ``Should parse number as uint128`` () =
            let expected = UInt128.MaxValue
            let actual =
                Parse.uint128
                |> Parser.parse (string expected)
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<UInt128>, "Expected a uint128 number.", Some "1.1" ]
            let actual =
                Parse.uint128
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value has a fractional part`` () =
            let expected = [ "$", [], typeof<UInt128>, "Expected a uint128 number.", Some "1.234" ]
            let actual =
                Parse.uint128
                |> Parser.parse "1.234"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<UInt128>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.uint128
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Float =

        [<Fact>]
        let ``Should parse number as float`` () =
            let expected = Double.MaxValue
            let actual =
                Parse.float
                |> Parser.parse "1.7976931348623157E+308"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when number is above the range`` () =
            let expected = [ "$", [], typeof<float>, "Expected a float number.", Some "1e400" ]
            let actual =
                Parse.float
                |> Parser.parse "1e400"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<float>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.float
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Float32 =

        [<Fact>]
        let ``Should parse number as float32`` () =
            let expected = Single.MaxValue
            let actual =
                Parse.float32
                |> Parser.parse "3.40282346639e+38"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when number is above the range`` () =
            let expected = [ "$", [], typeof<float32>, "Expected a float32 number.", Some "1e40" ]
            let actual =
                Parse.float32
                |> Parser.parse "1e40"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<float32>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.float32
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Decimal =

        [<Fact>]
        let ``Should parse number as decimal`` () =
            let expected = Decimal.MaxValue
            let actual =
                Parse.decimal
                |> Parser.parse (string Decimal.MaxValue)
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<decimal>, "Expected a decimal number.", Some "1e999" ]
            let actual =
                Parse.decimal
                |> Parser.parse "1e999"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<decimal>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.decimal
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Byte =

        [<Fact>]
        let ``Should parse number as byte`` () =
            let expected = Byte.MaxValue
            let actual =
                Parse.byte
                |> Parser.parse "255"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<byte>, "Expected a byte number.", Some "256" ]
            let actual =
                Parse.byte
                |> Parser.parse "256"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<byte>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.byte
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module SByte =

        [<Fact>]
        let ``Should parse number as sbyte`` () =
            let expected = SByte.MaxValue
            let actual =
                Parse.sbyte
                |> Parser.parse "127"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<sbyte>, "Expected an sbyte number.", Some "128" ]
            let actual =
                Parse.sbyte
                |> Parser.parse "128"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            let expected = [ "$", [], typeof<sbyte>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.sbyte
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Char =

        [<Fact>]
        let ``Should parse string as char`` () =
            let expected = 'a'
            let actual =
                Parse.char
                |> Parser.parse "\"a\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<char>, "Expected a string length of 1.", Some "\"ab\"" ]
            let actual =
                Parse.char
                |> Parser.parse "\"ab\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<char>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.char
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module String =

        [<Fact>]
        let ``Should parse string as string`` () =
            let expected = "value"
            let actual =
                Parse.string
                |> Parser.parse "\"value\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<string>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.string
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module StringNonEmpty =

        [<Fact>]
        let ``Should parse string as non-empty string`` () =
            let expected = "value"
            let actual =
                Parse.stringNonEmpty
                |> Parser.parse "\"value\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when string is empty`` () =
            let expected = [ "$", [], typeof<string>, "Expected a non-empty string.", Some "\"\"" ]
            let actual =
                Parse.stringNonEmpty
                |> Parser.parse "\"\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when string is whitespace`` () =
            let expected = [ "$", [], typeof<string>, "Expected a non-empty string.", Some "\"  \"" ]
            let actual =
                Parse.stringNonEmpty
                |> Parser.parse "\"  \""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<string>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.stringNonEmpty
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module Regex =

        let private regex = Regex("^[0-9]+$")

        [<Fact>]
        let ``Should parse string as string with regex`` () =
            let expected = "12345"
            let actual =
                Parse.regex regex
                |> Parser.parse "\"12345\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when regex is null`` () =
            let actual () =
                Parse.regex null
                |> ignore
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.regex} to throw." actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<string>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.regex regex
                |> Parser.parse "1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when regex does not match`` () =
            let expected = [ "$", [], typeof<string>, "Expected the string to match '^[0-9]+$'.", Some "\"abc\"" ]
            let actual =
                Parse.regex regex
                |> Parser.parse "\"abc\""
            Expect.parserErrors expected actual

    module StringNumber =

        [<Fact>]
        let ``Should parse string as bigint`` () =
            let expected = BigInteger.Parse("1")
            let actual =
                Parse.stringNumber<bigint>
                |> Parser.parse "\"1\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse string as int`` () =
            let expected = 42
            let actual =
                Parse.stringNumber<int>
                |> Parser.parse "\"42\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse a string as float`` () =
            let expected = 1.234
            let actual =
                Parse.stringNumber<float>
                |> Parser.parse "\"1.234\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse a float string as NaN`` () =
            let actual =
                Parse.stringNumber<float>
                |> Parser.parse "\"NaN\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.isTrue Msg.none (Double.IsNaN actual)

        [<Fact>]
        let ``Should parse a float string as Infinity`` () =
            let expected = Double.PositiveInfinity
            let actual =
                Parse.stringNumber<float>
                |> Parser.parse "\"Infinity\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse a negative int string`` () =
            let expected = -42
            let actual =
                Parse.stringNumber<int>
                |> Parser.parse "\"-42\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse an int string with an exponent`` () =
            let expected = 1000
            let actual =
                Parse.stringNumber<int>
                |> Parser.parse "\"1e3\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<int>, "Expected an int string.", Some "\"a\"" ]
            let actual =
                Parse.stringNumber<int>
                |> Parser.parse "\"a\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when a bigint string has a fractional part`` () =
            let expected = [ "$", [], typeof<BigInteger>, "Expected a bigint string.", Some "\"1.234\"" ]
            let actual =
                Parse.stringNumber<bigint>
                |> Parser.parse "\"1.234\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when a bigint string has an exponent`` () =
            let expected = [ "$", [], typeof<BigInteger>, "Expected a bigint string.", Some "\"1e3\"" ]
            let actual =
                Parse.stringNumber<bigint>
                |> Parser.parse "\"1e3\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when an int string has a fractional part`` () =
            let expected = [ "$", [], typeof<int>, "Expected an int string.", Some "\"1.234\"" ]
            let actual =
                Parse.stringNumber<int>
                |> Parser.parse "\"1.234\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<int>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.stringNumber<int>
                |> Parser.parse "1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when string has whitespace`` () =
            let expected = [ "$", [], typeof<int>, "Expected an int string.", Some "\" 42 \"" ]
            let actual =
                Parse.stringNumber<int>
                |> Parser.parse "\" 42 \""
            Expect.parserErrors expected actual

    module Base64String =

        [<Fact>]
        let ``Should parse string as base64 string`` () =
            let expected = "aGVsbG8gc3RyYW5nZXIh"
            let actual =
                Parse.base64String
                |> Parser.parse "\"aGVsbG8gc3RyYW5nZXIh\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<string>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.base64String
                |> Parser.parse "1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<string>, "Expected a base64 string.", Some "\"abc\"" ]
            let actual =
                Parse.base64String
                |> Parser.parse "\"abc\""
            Expect.parserErrors expected actual

    module Base64Bytes =

        [<Fact>]
        let ``Should parse string as base64 byte array`` () =
            let expected = Convert.FromBase64String("aGVsbG8gc3RyYW5nZXIh")
            let actual =
                Parse.base64Bytes
                |> Parser.parse "\"aGVsbG8gc3RyYW5nZXIh\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<byte array>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.base64Bytes
                |> Parser.parse "1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<byte array>, "Expected a base64 string.", Some "\"abc\"" ]
            let actual =
                Parse.base64Bytes
                |> Parser.parse "\"abc\""
            Expect.parserErrors expected actual

    module BigInt =

        [<Fact>]
        let ``Should parse number as bigint`` () =
            let expected = BigInteger.Parse("123456789012345678901234567890")
            let actual =
                Parse.bigint
                |> Parser.parse "123456789012345678901234567890"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<BigInteger>, "Expected a bigint number.", Some "1.1" ]
            let actual =
                Parse.bigint
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<BigInteger>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.bigint
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Half =

        [<Fact>]
        let ``Should parse number as Half`` () =
            let expected = Half.Parse("1.2345", CultureInfo.InvariantCulture)
            let actual =
                Parse.half
                |> Parser.parse "1.2345"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse the maximum Half value`` () =
            let expected = Half.MaxValue
            let actual =
                Parse.half
                |> Parser.parse "65504"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse the minimum Half value`` () =
            let expected = Half.MinValue
            let actual =
                Parse.half
                |> Parser.parse "-65504"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse number that underflows to zero`` () =
            let expected = Half.Zero
            let actual =
                Parse.half
                |> Parser.parse "1e-10"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when number is above the range`` () =
            let expected = [ "$", [], typeof<Half>, "Expected a Half number.", Some "999999" ]
            let actual =
                Parse.half
                |> Parser.parse "999999"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when number is below the range`` () =
            let expected = [ "$", [], typeof<Half>, "Expected a Half number.", Some "-999999" ]
            let actual =
                Parse.half
                |> Parser.parse "-999999"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when number is just above the maximum`` () =
            let expected = [ "$", [], typeof<Half>, "Expected a Half number.", Some "65536" ]
            let actual =
                Parse.half
                |> Parser.parse "65536"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<Half>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.half
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Bool =

        [<Fact>]
        let ``Should parse true as bool`` () =
            let expected = true
            let actual =
                Parse.bool
                |> Parser.parse "true"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not a bool`` () =
            let expected = [ "$", [], typeof<bool>, "Expected Bool, but got Number.", Some "1" ]
            let actual =
                Parse.bool
                |> Parser.parse "1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse false as bool`` () =
            let expected = false
            let actual =
                Parse.bool
                |> Parser.parse "false"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

    module Guid =

        [<Fact>]
        let ``Should parse string as Guid`` () =
            let expected = Guid.Parse("fb245a37-2de1-4cc5-b41b-1c6e68866b68")
            let actual =
                Parse.guid
                |> Parser.parse "\"fb245a37-2de1-4cc5-b41b-1c6e68866b68\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<Guid>, "Expected a Guid string.", Some "\"invalid\"" ]
            let actual =
                Parse.guid
                |> Parser.parse "\"invalid\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<Guid>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.guid
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module GuidExact =

        [<Fact>]
        let ``Should parse string as Guid`` () =
            let expected = Guid.Parse("fb245a372de14cc5b41b1c6e68866b68")
            let actual =
                Parse.guidExact "N"
                |> Parser.parse "\"fb245a372de14cc5b41b1c6e68866b68\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when format is incorrect`` () =
            let expected = [ "$", [], typeof<Guid>, "Expected a Guid 'N' string.", Some "\"1732f607-fc13-4ed3-a54e-7851343278a5\"" ]
            let actual =
                Parse.guidExact "N"
                |> Parser.parse "\"1732f607-fc13-4ed3-a54e-7851343278a5\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when format is null`` () =
            let actual () =
                Parse.guidExact null
                |> ignore
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.guidExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is empty`` () =
            let actual () =
                Parse.guidExact String.Empty
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.guidExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            let actual () =
                Parse.guidExact "Q"
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.guidExact} to throw." actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<Guid>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.guidExact "N"
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module Unit =

        [<Fact>]
        let ``Should parse null as unit`` () =
            let expected = ()
            let actual =
                Parse.unit
                |> Parser.parse "null"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not null`` () =
            let expected = [ "$", [], typeof<unit>, "Expected Null, but got Number.", Some "1" ]
            let actual =
                Parse.unit
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module None =

        [<Fact>]
        let ``Should not parse element and return unit`` () =
            let expected = ()
            let actual =
                Parse.none
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

    module Enum =

        type StringEnum =
            | A = 0

        [<Fact>]
        let ``Should parse string as enum`` () =
            let expected = StringEnum.A
            let actual =
                Parse.enum
                |> Parser.parse "\"A\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<StringEnum>, "Expected a value of StringEnum.", Some "\"B\"" ]
            let actual =
                Parse.enum<StringEnum>
                |> Parser.parse "\"B\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<StringEnum>, "Expected String, but got Bool.", Some "true" ]
            let actual =
                Parse.enum<StringEnum>
                |> Parser.parse "true"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when numeric string is not defined`` () =
            let expected = [ "$", [], typeof<StringEnum>, "Expected a value of StringEnum.", Some "\"1\"" ]
            let actual =
                Parse.enum<StringEnum>
                |> Parser.parse "\"1\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse string as enum ignoring case`` () =
            let expected = StringEnum.A
            let actual =
                Parse.enum
                |> Parser.parse "\"a\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

    module IntEnum =

        type IntEnum =
            | A = 1

        [<Flags>]
        type FlagsIntEnum =
            | None = 0
            | A = 1
            | B = 2

        type SparseEnum =
            | A = -1
            | B = 5
            | C = 100

        [<Fact>]
        let ``Should parse number as int enum`` () =
            let expected = IntEnum.A
            let actual =
                Parse.intEnum
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<IntEnum>, "Expected a value of IntEnum.", Some "2" ]
            let actual =
                Parse.intEnum<IntEnum>
                |> Parser.parse "2"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<IntEnum>, "Expected an int number.", Some "1.1" ]
            let actual =
                Parse.intEnum<IntEnum>
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<IntEnum>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.intEnum<IntEnum>
                |> Parser.parse "true"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse values that are not contiguous`` () =
            let expected = [| SparseEnum.A; SparseEnum.B; SparseEnum.C |]
            let actual =
                Parse.array Parse.intEnum<SparseEnum>
                |> Parser.parse "[-1, 5, 100]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is between defined values`` () =
            let expected = [ "$", [], typeof<SparseEnum>, "Expected a value of SparseEnum.", Some "4" ]
            let actual =
                Parse.intEnum<SparseEnum>
                |> Parser.parse "4"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when flags are combined`` () =
            let expected = [ "$", [], typeof<FlagsIntEnum>, "Expected a value of FlagsIntEnum.", Some "3" ]
            let actual =
                Parse.intEnum<FlagsIntEnum>
                |> Parser.parse "3"
            Expect.parserErrors expected actual

    module Int16Enum =

        type Int16Enum =
            | A = 1s

        [<Fact>]
        let ``Should parse number as int16 enum`` () =
            let expected = Int16Enum.A
            let actual =
                Parse.int16Enum
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<Int16Enum>, "Expected a value of Int16Enum.", Some "2" ]
            let actual =
                Parse.int16Enum<Int16Enum>
                |> Parser.parse "2"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<Int16Enum>, "Expected an int16 number.", Some "1.1" ]
            let actual =
                Parse.int16Enum<Int16Enum>
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<Int16Enum>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.int16Enum<Int16Enum>
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Int64Enum =

        type Int64Enum =
            | A = 1L

        [<Fact>]
        let ``Should parse number as int64 enum`` () =
            let expected = Int64Enum.A
            let actual =
                Parse.int64Enum
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<Int64Enum>, "Expected a value of Int64Enum.", Some "2" ]
            let actual =
                Parse.int64Enum<Int64Enum>
                |> Parser.parse "2"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<Int64Enum>, "Expected an int64 number.", Some "1.1" ]
            let actual =
                Parse.int64Enum<Int64Enum>
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<Int64Enum>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.int64Enum<Int64Enum>
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module UInt16Enum =

        type UInt16Enum =
            | A = 1us

        [<Fact>]
        let ``Should parse number as uint16 enum`` () =
            let expected = UInt16Enum.A
            let actual =
                Parse.uint16Enum
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<UInt16Enum>, "Expected a value of UInt16Enum.", Some "2" ]
            let actual =
                Parse.uint16Enum<UInt16Enum>
                |> Parser.parse "2"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<UInt16Enum>, "Expected a uint16 number.", Some "1.1" ]
            let actual =
                Parse.uint16Enum<UInt16Enum>
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<UInt16Enum>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.uint16Enum<UInt16Enum>
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module UInt32Enum =

        type UInt32Enum =
            | A = 1u

        [<Fact>]
        let ``Should parse number as uint32 enum`` () =
            let expected = UInt32Enum.A
            let actual =
                Parse.uint32Enum
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<UInt32Enum>, "Expected a value of UInt32Enum.", Some "2" ]
            let actual =
                Parse.uint32Enum<UInt32Enum>
                |> Parser.parse "2"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<UInt32Enum>, "Expected a uint number.", Some "1.1" ]
            let actual =
                Parse.uint32Enum<UInt32Enum>
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<UInt32Enum>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.uint32Enum<UInt32Enum>
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module UInt64Enum =

        type UInt64Enum =
            | A = 1UL
            | Max = 18446744073709551615UL

        [<Fact>]
        let ``Should parse number as uint64 enum`` () =
            let expected = UInt64Enum.A
            let actual =
                Parse.uint64Enum
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse maximum value`` () =
            let expected = UInt64Enum.Max
            let actual =
                Parse.uint64Enum
                |> Parser.parse "18446744073709551615"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<UInt64Enum>, "Expected a value of UInt64Enum.", Some "2" ]
            let actual =
                Parse.uint64Enum<UInt64Enum>
                |> Parser.parse "2"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<UInt64Enum>, "Expected a uint64 number.", Some "1.1" ]
            let actual =
                Parse.uint64Enum<UInt64Enum>
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<UInt64Enum>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.uint64Enum<UInt64Enum>
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module ByteEnum =

        type ByteEnum =
            | A = 1uy

        [<Fact>]
        let ``Should parse number as byte enum`` () =
            let expected = ByteEnum.A
            let actual =
                Parse.byteEnum
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<ByteEnum>, "Expected a value of ByteEnum.", Some "2" ]
            let actual =
                Parse.byteEnum<ByteEnum>
                |> Parser.parse "2"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<ByteEnum>, "Expected a byte number.", Some "1.1" ]
            let actual =
                Parse.byteEnum<ByteEnum>
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<ByteEnum>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.byteEnum<ByteEnum>
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module SByteEnum =

        type SByteEnum =
            | A = 1y

        [<Fact>]
        let ``Should parse number as sbyte enum`` () =
            let expected = SByteEnum.A
            let actual =
                Parse.sbyteEnum
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            let expected = [ "$", [], typeof<SByteEnum>, "Expected a value of SByteEnum.", Some "2" ]
            let actual =
                Parse.sbyteEnum<SByteEnum>
                |> Parser.parse "2"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<SByteEnum>, "Expected an sbyte number.", Some "1.1" ]
            let actual =
                Parse.sbyteEnum<SByteEnum>
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<SByteEnum>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.sbyteEnum<SByteEnum>
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module TimeOnly =

        [<Fact>]
        let ``Should parse string as TimeOnly`` () =
            let expected = TimeOnly.Parse("17:28:45")
            let actual =
                Parse.timeOnly
                |> Parser.parse "\"2025-05-13T17:28:45\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<TimeOnly>, "Expected a TimeOnly string.", Some "\"17:2845\"" ]
            let actual =
                Parse.timeOnly
                |> Parser.parse "\"17:2845\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<TimeOnly>, "Expected String, but got Bool.", Some "true" ]
            let actual =
                Parse.timeOnly
                |> Parser.parse "true"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse time string as TimeOnly`` () =
            let expected = TimeOnly(17, 28, 45)
            let actual =
                Parse.timeOnly
                |> Parser.parse "\"17:28:45\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

    module TimeOnlyExact =

        [<Fact>]
        let ``Should parse string as TimeOnly exact`` () =
            let expected = TimeOnly.Parse("17:28:45")
            let actual =
                Parse.timeOnlyExact "HHmmss"
                |> Parser.parse "\"172845\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when format is incorrect`` () =
            let expected = [ "$", [], typeof<TimeOnly>, "Expected a TimeOnly 'HH:mm:ss' string.", Some "\"172845\"" ]
            let actual =
                Parse.timeOnlyExact "HH:mm:ss"
                |> Parser.parse "\"172845\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when format is null`` () =
            let actual () =
                Parse.timeOnlyExact null
                |> ignore
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.timeOnlyExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is empty`` () =
            let actual () =
                Parse.timeOnlyExact String.Empty
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.timeOnlyExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            let actual () =
                Parse.timeOnlyExact "Q"
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.timeOnlyExact} to throw." actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<TimeOnly>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.timeOnlyExact "HHmmss"
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module TimeSpan =

        [<Fact>]
        let ``Should parse string as TimeSpan`` () =
            let expected = TimeSpan.Parse("1:23:45")
            let actual =
                Parse.timeSpan
                |> Parser.parse "\"1:23:45\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<TimeSpan>, "Expected a TimeSpan string.", Some "\"1:2345\"" ]
            let actual =
                Parse.timeSpan
                |> Parser.parse "\"1:2345\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<TimeSpan>, "Expected String, but got Bool.", Some "true" ]
            let actual =
                Parse.timeSpan
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module TimeSpanExact =

        [<Fact>]
        let ``Should parse string as TimeSpan exact`` () =
            let expected = TimeSpan.Parse("01:23:45")
            let actual =
                Parse.timeSpanExact "hhmmss"
                |> Parser.parse "\"012345\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when format is incorrect`` () =
            let expected = [ "$", [], typeof<TimeSpan>, "Expected a TimeSpan 'hhmmss' string.", Some "\"01:23:45\"" ]
            let actual =
                Parse.timeSpanExact "hhmmss"
                |> Parser.parse "\"01:23:45\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when format is null`` () =
            let actual () =
                Parse.timeSpanExact null
                |> ignore
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.timeSpanExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is empty`` () =
            let actual () =
                Parse.timeSpanExact String.Empty
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.timeSpanExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            let actual () =
                Parse.timeSpanExact "Q"
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.timeSpanExact} to throw." actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<TimeSpan>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.timeSpanExact @"hh\mm\ss"
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module DateOnly =

        [<Fact>]
        let ``Should parse string as DateOnly`` () =
            let expected = DateOnly.Parse("2025-05-13")
            let actual =
                Parse.dateOnly
                |> Parser.parse "\"2025-05-13\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            let expected = [ "$", [], typeof<DateOnly>, "Expected a DateOnly 'yyyy-MM-dd' string.", Some "\"01/01/2001\"" ]
            let actual =
                Parse.dateOnly
                |> Parser.parse "\"01/01/2001\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<DateOnly>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.dateOnly
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module DateOnlyExact =

        [<Fact>]
        let ``Should parse string as DateOnly exact`` () =
            let expected = DateOnly.Parse("2025-05-13")
            let actual =
                Parse.dateOnlyExact "yyyyMMdd"
                |> Parser.parse "\"20250513\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when format is incorrect`` () =
            let expected = [ "$", [], typeof<DateOnly>, "Expected a DateOnly 'yyyyMMdd' string.", Some "\"2025-05-13\"" ]
            let actual =
                Parse.dateOnlyExact "yyyyMMdd"
                |> Parser.parse "\"2025-05-13\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when format is null`` () =
            let actual () =
                Parse.dateOnlyExact null
                |> ignore
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.dateOnlyExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is empty`` () =
            let actual () =
                Parse.dateOnlyExact String.Empty
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateOnlyExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            let actual () =
                Parse.dateOnlyExact "Q"
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateOnlyExact} to throw." actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<DateOnly>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.dateOnlyExact "yyyyMMdd"
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module DateTime =

        [<Fact>]
        let ``Should parse string as DateTime`` () =
            let expected = DateTime(2025, 5, 13, 17, 28, 45), DateTimeKind.Unspecified
            let actual =
                Parse.dateTime
                |> Parser.parse "\"2025-05-13T17:28:45\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Kind
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when string ends with Z`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a local DateTime string.", Some "\"2025-05-13T17:28:45Z\"" ]
            let actual =
                Parse.dateTime
                |> Parser.parse "\"2025-05-13T17:28:45Z\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when string has a zero offset`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a local DateTime string.", Some "\"2025-05-13T17:28:45+00:00\"" ]
            let actual =
                Parse.dateTime
                |> Parser.parse "\"2025-05-13T17:28:45+00:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when string has a positive offset`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a local DateTime string.", Some "\"2025-05-13T17:28:45+02:00\"" ]
            let actual =
                Parse.dateTime
                |> Parser.parse "\"2025-05-13T17:28:45+02:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when string has a negative offset`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a local DateTime string.", Some "\"2025-05-13T17:28:45-05:00\"" ]
            let actual =
                Parse.dateTime
                |> Parser.parse "\"2025-05-13T17:28:45-05:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a local DateTime string.", Some "\"2025-05-13T172845\"" ]
            let actual =
                Parse.dateTime
                |> Parser.parse "\"2025-05-13T172845\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.dateTime
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module DateTimeUtc =

        [<Fact>]
        let ``Should parse string ending in Z as DateTime UTC`` () =
            let expected = DateTime(2025, 5, 25, 10, 0, 0, DateTimeKind.Utc), DateTimeKind.Utc
            let actual =
                Parse.dateTimeUtc
                |> Parser.parse "\"2025-05-25T10:00:00Z\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Kind
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse string with a zero offset as DateTime UTC`` () =
            let expected = DateTime(2025, 5, 25, 10, 0, 0, DateTimeKind.Utc), DateTimeKind.Utc
            let actual =
                Parse.dateTimeUtc
                |> Parser.parse "\"2025-05-25T10:00:00+00:00\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Kind
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when string has a positive offset`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a UTC DateTime string.", Some "\"2025-05-25T12:00:00+02:00\"" ]
            let actual =
                Parse.dateTimeUtc
                |> Parser.parse "\"2025-05-25T12:00:00+02:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when string has a negative offset`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a UTC DateTime string.", Some "\"2025-05-25T05:00:00-05:00\"" ]
            let actual =
                Parse.dateTimeUtc
                |> Parser.parse "\"2025-05-25T05:00:00-05:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when string has no offset`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a UTC DateTime string.", Some "\"2025-05-25T10:00:00\"" ]
            let actual =
                Parse.dateTimeUtc
                |> Parser.parse "\"2025-05-25T10:00:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a UTC DateTime string.", Some "\"2025-05-25100000\"" ]
            let actual =
                Parse.dateTimeUtc
                |> Parser.parse "\"2025-05-25100000\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.dateTimeUtc
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module DateTimeExact =

        [<Fact>]
        let ``Should parse string as DateTime`` () =
            let expected = DateTime(2025, 5, 13, 17, 28, 45), DateTimeKind.Unspecified
            let actual =
                Parse.dateTimeExact "yyyy-MM-dd HH:mm:ss"
                |> Parser.parse "\"2025-05-13 17:28:45\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Kind
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse string without offset when format allows an offset`` () =
            let expected = DateTime(2025, 5, 13, 17, 28, 45), DateTimeKind.Unspecified
            let actual =
                Parse.dateTimeExact "yyyy-MM-ddTHH:mm:ssK"
                |> Parser.parse "\"2025-05-13T17:28:45\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Kind
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when string ends with Z`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a local DateTime 'yyyy-MM-ddTHH:mm:ssK' string.", Some "\"2025-05-13T17:28:45Z\"" ]
            let actual =
                Parse.dateTimeExact "yyyy-MM-ddTHH:mm:ssK"
                |> Parser.parse "\"2025-05-13T17:28:45Z\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when string has an offset`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a local DateTime 'yyyy-MM-ddTHH:mm:ssK' string.", Some "\"2025-05-13T17:28:45+02:00\"" ]
            let actual =
                Parse.dateTimeExact "yyyy-MM-ddTHH:mm:ssK"
                |> Parser.parse "\"2025-05-13T17:28:45+02:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when format requires an offset`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a local DateTime 'yyyy-MM-dd HH:mm:ss zzz' string.", Some "\"2025-05-13 17:28:45 +02:00\"" ]
            let actual =
                Parse.dateTimeExact "yyyy-MM-dd HH:mm:ss zzz"
                |> Parser.parse "\"2025-05-13 17:28:45 +02:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when format is incorrect`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected a local DateTime 'yyyy-MM-dd HH:mm:ss' string.", Some "\"2025-05-13T17:28:45\"" ]
            let actual =
                Parse.dateTimeExact "yyyy-MM-dd HH:mm:ss"
                |> Parser.parse "\"2025-05-13T17:28:45\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when format is null`` () =
            let actual () =
                Parse.dateTimeExact null
                |> ignore
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.dateTimeExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is empty`` () =
            let actual () =
                Parse.dateTimeExact String.Empty
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateTimeExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            let actual () =
                Parse.dateTimeExact "Q"
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateTimeExact} to throw." actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<DateTime>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.dateTimeExact "yyyy-MM-dd HH:mm:ss"
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module DateTimeOffset =

        [<Fact>]
        let ``Should parse string with a positive offset as DateTimeOffset`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.FromHours 2.0), TimeSpan.FromHours 2.0
            let actual =
                Parse.dateTimeOffset
                |> Parser.parse "\"2025-05-13T17:28:45+02:00\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Offset
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse string with a negative offset as DateTimeOffset`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.FromHours -5.0), TimeSpan.FromHours -5.0
            let actual =
                Parse.dateTimeOffset
                |> Parser.parse "\"2025-05-13T17:28:45-05:00\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Offset
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse string ending in Z as DateTimeOffset`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.Zero), TimeSpan.Zero
            let actual =
                Parse.dateTimeOffset
                |> Parser.parse "\"2025-05-13T17:28:45Z\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Offset
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when string has no offset`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected a DateTimeOffset string.", Some "\"2025-05-13T17:28:45\"" ]
            let actual =
                Parse.dateTimeOffset
                |> Parser.parse "\"2025-05-13T17:28:45\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected a DateTimeOffset string.", Some "\"2025-05-13T172845\"" ]
            let actual =
                Parse.dateTimeOffset
                |> Parser.parse "\"2025-05-13T172845\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.dateTimeOffset
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module DateTimeOffsetUtc =

        [<Fact>]
        let ``Should parse string ending in Z as DateTimeOffset UTC`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.Zero), TimeSpan.Zero
            let actual =
                Parse.dateTimeOffsetUtc
                |> Parser.parse "\"2025-05-13T17:28:45Z\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Offset
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse string with a zero offset as DateTimeOffset UTC`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.Zero), TimeSpan.Zero
            let actual =
                Parse.dateTimeOffsetUtc
                |> Parser.parse "\"2025-05-13T17:28:45+00:00\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Offset
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when string has a positive offset`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected a UTC DateTimeOffset string.", Some "\"2025-05-13T17:28:45+02:00\"" ]
            let actual =
                Parse.dateTimeOffsetUtc
                |> Parser.parse "\"2025-05-13T17:28:45+02:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when string has a negative offset`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected a UTC DateTimeOffset string.", Some "\"2025-05-13T17:28:45-05:00\"" ]
            let actual =
                Parse.dateTimeOffsetUtc
                |> Parser.parse "\"2025-05-13T17:28:45-05:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when string has no offset`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected a UTC DateTimeOffset string.", Some "\"2025-05-13T17:28:45\"" ]
            let actual =
                Parse.dateTimeOffsetUtc
                |> Parser.parse "\"2025-05-13T17:28:45\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected a UTC DateTimeOffset string.", Some "\"2025-05-13T172845\"" ]
            let actual =
                Parse.dateTimeOffsetUtc
                |> Parser.parse "\"2025-05-13T172845\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.dateTimeOffsetUtc
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module DateTimeOffsetExact =

        [<Fact>]
        let ``Should parse string as DateTimeOffset`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.FromHours 2.0), TimeSpan.FromHours 2.0
            let actual =
                Parse.dateTimeOffsetExact "yyyy-MM-dd HH:mm:ss zzz"
                |> Parser.parse "\"2025-05-13 17:28:45 +02:00\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Offset
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse string ending in Z as DateTimeOffset`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.Zero), TimeSpan.Zero
            let actual =
                Parse.dateTimeOffsetExact "yyyy-MM-ddTHH:mm:ssK"
                |> Parser.parse "\"2025-05-13T17:28:45Z\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
                |> fun x -> x, x.Offset
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when string has no offset`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected a DateTimeOffset 'yyyy-MM-ddTHH:mm:ssK' string.", Some "\"2025-05-13T17:28:45\"" ]
            let actual =
                Parse.dateTimeOffsetExact "yyyy-MM-ddTHH:mm:ssK"
                |> Parser.parse "\"2025-05-13T17:28:45\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when format has no offset`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected a DateTimeOffset 'yyyy-MM-dd HH:mm:ss' string.", Some "\"2025-05-13 17:28:45\"" ]
            let actual =
                Parse.dateTimeOffsetExact "yyyy-MM-dd HH:mm:ss"
                |> Parser.parse "\"2025-05-13 17:28:45\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when format is incorrect`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected a DateTimeOffset 'yyyy-MM-dd HH:mm:ss zzz' string.", Some "\"2025-05-13T17:28:45+02:00\"" ]
            let actual =
                Parse.dateTimeOffsetExact "yyyy-MM-dd HH:mm:ss zzz"
                |> Parser.parse "\"2025-05-13T17:28:45+02:00\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when format is null`` () =
            let actual () =
                Parse.dateTimeOffsetExact null
                |> ignore
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.dateTimeOffsetExact} to throw." actual
        [<Fact>]
        let ``Should fail when format is empty`` () =
            let actual () =
                Parse.dateTimeOffsetExact String.Empty
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateTimeOffsetExact} to throw." actual

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            let actual () =
                Parse.dateTimeOffsetExact "Q"
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateTimeOffsetExact} to throw." actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.dateTimeOffsetExact "yyyy-MM-dd HH:mm:ss zzz"
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module UnixSeconds =

        [<Fact>]
        let ``Should parse string as DateTimeOffset from Unix seconds`` () =
            let expected = DateTimeOffset.Parse("2026-07-05T20:06:58+00:00")
            let actual =
                Parse.unixSeconds
                |> Parser.parse "1783282018"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected an int64 number.", Some "100.5" ]
            let actual =
                Parse.unixSeconds
                |> Parser.parse "100.5"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when timestamp is out of range`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Unix timestamp was out of range.", Some "99999999999999" ]
            let actual =
                Parse.unixSeconds
                |> Parser.parse "99999999999999"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.unixSeconds
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module UnixMilliseconds =

        [<Fact>]
        let ``Should parse string as DateTimeOffset from Unix milliseconds`` () =
            let expected = DateTimeOffset.Parse("2026-07-05T20:18:12.255+00:00")
            let actual =
                Parse.unixMilliseconds
                |> Parser.parse "1783282692255"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected an int64 number.", Some "100.5" ]
            let actual =
                Parse.unixMilliseconds
                |> Parser.parse "100.5"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when timestamp is out of range`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Unix timestamp was out of range.", Some "99999999999999999" ]
            let actual =
                Parse.unixMilliseconds
                |> Parser.parse "99999999999999999"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            let expected = [ "$", [], typeof<DateTimeOffset>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.unixMilliseconds
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Uri =

        [<Fact>]
        let ``Should parse string as Uri`` () =
            let expected = Uri("https://www.example.com/path?query=value")
            let actual =
                Parse.uri UriKind.Absolute
                |> Parser.parse "\"https://www.example.com/path?query=value\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<Uri>, "Expected a Uri 'Absolute' string.", Some "\"123\"" ]
            let actual =
                Parse.uri UriKind.Absolute
                |> Parser.parse "\"123\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<Uri>, "Expected String, but got Bool.", Some "true" ]
            let actual =
                Parse.uri UriKind.Absolute
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Version =

        [<Fact>]
        let ``Should parse string as Version`` () =
            let expected = Version(1, 2)
            let actual =
                Parse.version
                |> Parser.parse "\"1.2\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<Version>, "Expected a Version string.", Some "\"1\"" ]
            let actual =
                Parse.version
                |> Parser.parse "\"1\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<Version>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.version
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module IpAddress =

        [<Fact>]
        let ``Should parse string as IPAddress`` () =
            let expected = IPAddress.Parse("192.168.1.1")
            let actual =
                Parse.ipAddress
                |> Parser.parse "\"192.168.1.1\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<IPAddress>, "Expected an IPAddress string.", Some "\"true\"" ]
            let actual =
                Parse.ipAddress
                |> Parser.parse "\"true\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<IPAddress>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.ipAddress
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module MailAddress =

        [<Fact>]
        let ``Should parse string as MailAddress`` () =
            let expected = MailAddress.TryCreate("test@domain.com") |> snd
            let actual =
                Parse.mailAddress
                |> Parser.parse "\"test@domain.com\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<MailAddress>, "Expected a MailAddress string.", Some "\"test\"" ]
            let actual =
                Parse.mailAddress
                |> Parser.parse "\"test\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<MailAddress>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.mailAddress
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module RegionInfo =

        [<Fact>]
        let ``Should parse string as RegionInfo`` () =
            let expected = RegionInfo("SE")
            let actual =
                Parse.regionInfo
                |> Parser.parse "\"SE\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<RegionInfo>, "The region name abc should not correspond to neutral culture; a specific culture name is required. (Parameter 'name')", Some "\"abc\"" ]
            let actual =
                Parse.regionInfo
                |> Parser.parse "\"abc\""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            let expected = [ "$", [], typeof<RegionInfo>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.regionInfo
                |> Parser.parse "1"
            Expect.parserErrors expected actual

    module Choose =

        [<Fact>]
        let ``Should skip elements that fail to parse`` () =
            let expected = seq [ 1; 2; 3; ]
            let actual: _ array =
                Parse.choose Parse.int
                |> Parser.parse """[ 1, null, 2, 3, "4" ]"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<int array>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.choose Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse an empty array`` () =
            let expected: int array = [||]
            let actual =
                Parse.choose Parse.int
                |> Parser.parse "[]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

    module List =

        [<Fact>]
        let ``Should parse array as value list`` () =
            let expected = [ 1; 2; 3; ]
            let actual: _ list =
                Parse.list Parse.int
                |> Parser.parse "[ 1, 2, 3 ]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [
                "$[0]", [], typeof<int>, "Expected Number, but got String.", Some "\"1\""
                "$[1]", [], typeof<int>, "Expected Number, but got String.", Some "\"2\""
                "$[2]", [], typeof<int>, "Expected Number, but got String.", Some "\"3\""
            ]
            let actual =
                Parse.list Parse.int
                |> Parser.parse """[ "1", "2", "3" ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<int list>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.list Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse an empty array`` () =
            let expected: int list = []
            let actual =
                Parse.list Parse.int
                |> Parser.parse "[]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should only report the elements that fail to parse`` () =
            let expected = [ "$[1]", [], typeof<int>, "Expected Number, but got String.", Some "\"2\"" ]
            let actual =
                Parse.list Parse.int
                |> Parser.parse """[ 1, "2", 3 ]"""
            Expect.parserErrors expected actual

    module Array =

        [<Fact>]
        let ``Should parse array as value array`` () =
            let expected = [| 1; 2; 3; |]
            let actual: _ array =
                Parse.array Parse.int
                |> Parser.parse "[ 1, 2, 3 ]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [
                "$[0]", [], typeof<int>, "Expected Number, but got String.", Some "\"1\""
                "$[1]", [], typeof<int>, "Expected Number, but got String.", Some "\"2\""
                "$[2]", [], typeof<int>, "Expected Number, but got String.", Some "\"3\""
            ]
            let actual =
                Parse.array Parse.int
                |> Parser.parse """[ "1", "2", "3" ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<int array>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.array Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse an empty array`` () =
            let expected: int array = [||]
            let actual =
                Parse.array Parse.int
                |> Parser.parse "[]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should only report the elements that fail to parse`` () =
            let expected = [ "$[1]", [], typeof<int>, "Expected Number, but got String.", Some "\"2\"" ]
            let actual =
                Parse.array Parse.int
                |> Parser.parse """[ 1, "2", 3 ]"""
            Expect.parserErrors expected actual

    module Set =

        [<Fact>]
        let ``Should parse array as value Set`` () =
            let expected = Set [ 1; 2; 3; ]
            let actual: _ Set =
                Parse.set Parse.int
                |> Parser.parse "[ 1, 2, 3 ]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [
                "$[0]", [], typeof<int>, "Expected Number, but got String.", Some "\"1\""
                "$[1]", [], typeof<int>, "Expected Number, but got String.", Some "\"2\""
                "$[2]", [], typeof<int>, "Expected Number, but got String.", Some "\"3\""
            ]
            let actual =
                Parse.set Parse.int
                |> Parser.parse """[ "1", "2", "3" ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<Set<int>>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.set Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse an empty array`` () =
            let expected: Set<int> = Set.empty
            let actual =
                Parse.set Parse.int
                |> Parser.parse "[]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should only report the elements that fail to parse`` () =
            let expected = [ "$[1]", [], typeof<int>, "Expected Number, but got String.", Some "\"2\"" ]
            let actual =
                Parse.set Parse.int
                |> Parser.parse """[ 1, "2", 3 ]"""
            Expect.parserErrors expected actual

    module HashSet =

        [<Fact>]
        let ``Should parse array as value HashSet`` () =
            let expected = HashSet [ 1; 2; 3; ]
            let actual: _ HashSet =
                Parse.hashSet Parse.int
                |> Parser.parse "[ 1, 2, 3 ]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [
                "$[0]", [], typeof<int>, "Expected Number, but got String.", Some "\"1\""
                "$[1]", [], typeof<int>, "Expected Number, but got String.", Some "\"2\""
                "$[2]", [], typeof<int>, "Expected Number, but got String.", Some "\"3\""
            ]
            let actual =
                Parse.hashSet Parse.int
                |> Parser.parse """[ "1", "2", "3" ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<HashSet<int>>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.hashSet Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse an empty array`` () =
            let expected: HashSet<int> = HashSet<int>()
            let actual =
                Parse.hashSet Parse.int
                |> Parser.parse "[]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should only report the elements that fail to parse`` () =
            let expected = [ "$[1]", [], typeof<int>, "Expected Number, but got String.", Some "\"2\"" ]
            let actual =
                Parse.hashSet Parse.int
                |> Parser.parse """[ 1, "2", 3 ]"""
            Expect.parserErrors expected actual

    module Index =

        [<Fact>]
        let ``Should parse array at index`` () =
            let expected = 1
            let actual =
                Parse.index 0 Parse.int
                |> Parser.parse "[ 1, 2, 3 ]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when index is out of range`` () =
            let expected = [ "$[3]", [], typeof<int>, "Index was out of range.", None ]
            let actual =
                Parse.index 3 Parse.int
                |> Parser.parse "[ 1, 2, 3 ]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when index is negative`` () =
            let actual () =
                Parse.index -1 Parse.int
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.index} to throw." actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$[1]", [], typeof<int>, "Expected Number, but got String.", Some "\"2\"" ]
            let actual =
                Parse.index 1 Parse.int
                |> Parser.parse """[ 1, "2", 3 ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<int>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.index 1 Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

    module First =

        [<Fact>]
        let ``Should parse array at first index`` () =
            let expected = 1
            let actual =
                Parse.first Parse.int
                |> Parser.parse "[ 1, 2, 3 ]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when array is empty`` () =
            let expected = [ "$[0]", [], typeof<int>, "Index was out of range.", None ]
            let actual =
                Parse.first Parse.int
                |> Parser.parse "[]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$[0]", [], typeof<int>, "Expected Number, but got String.", Some "\"1\"" ]
            let actual =
                Parse.first Parse.int
                |> Parser.parse """[ "1", 2, 3 ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<int>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.first Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

    module Last =

        [<Fact>]
        let ``Should parse array at last index`` () =
            let expected = 3
            let actual =
                Parse.last Parse.int
                |> Parser.parse "[ 1, 2, 3 ]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when array is empty`` () =
            let expected = [ "$[0]", [], typeof<int>, "Index was out of range.", None ]
            let actual =
                Parse.last Parse.int
                |> Parser.parse "[]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$[2]", [], typeof<int>, "Expected Number, but got String.", Some "\"3\"" ]
            let actual =
                Parse.last Parse.int
                |> Parser.parse """[ 1, 2, "3" ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<int>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.last Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

    module Map =

        [<Fact>]
        let ``Should parse object properties as IDictionary`` () =
            let expected = Map [ "key1", 1; "key2", 2; "key3", 3 ]
            let actual: Map<_,_> =
                Parse.map Parse.int
                |> Parser.parse """{ "key1": 1, "key2": 2, "key3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not an object`` () =
            let expected = [ "$", [], typeof<Map<string, int>>, "Expected Object, but got Array.", None ]
            let actual =
                Parse.map Parse.int
                |> Parser.parse "[]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse duplicate keys`` () =
            let expected = Map [ "key1", 1; "key2", 2; "key3", 3 ]
            let actual =
                Parse.map Parse.int
                |> Parser.parse """{ "key1": 5, "key1": 1, "key2": 2, "key3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [
                "$.key1", [], typeof<int>, "Expected Number, but got String.", Some "\"1\""
                "$.key2", [], typeof<int>, "Expected Number, but got String.", Some "\"2\""
            ]
            let actual =
                Parse.map Parse.int
                |> Parser.parse """{ "key1": "1", "key2": "2", "key3": 3 }"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse an empty object`` () =
            let expected: Map<string, int> = Map.empty
            let actual =
                Parse.map Parse.int
                |> Parser.parse "{}"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

    module Dict =

        [<Fact>]
        let ``Should parse object properties as IDictionary`` () =
            let expected = seq [ "key1", 1; "key2", 2; "key3", 3 ] |> dict
            let actual: IDictionary<_,_> =
                Parse.dict Parse.int
                |> Parser.parse """{ "key1": 1, "key2": 2, "key3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not an object`` () =
            let expected = [ "$", [], typeof<IDictionary<string, int>>, "Expected Object, but got Array.", None ]
            let actual =
                Parse.dict Parse.int
                |> Parser.parse "[]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse duplicate keys`` () =
            let expected = dict [ "key1", 1; "key2", 2; "key3", 3; ]
            let actual =
                Parse.dict Parse.int
                |> Parser.parse """{ "key1": 5, "key1": 1, "key2": 2, "key3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [
                "$.key1", [], typeof<int>, "Expected Number, but got String.", Some "\"1\""
                "$.key2", [], typeof<int>, "Expected Number, but got String.", Some "\"2\""
            ]
            let actual =
                Parse.dict Parse.int
                |> Parser.parse """{ "key1": "1", "key2": "2", "key3": 3 }"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse an empty object`` () =
            let expected = Seq.empty<KeyValuePair<string, int>>
            let actual =
                Parse.dict Parse.int
                |> Parser.parse "{}"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

    module KeyValuePairs =

        [<Fact>]
        let ``Should parse object properties as KeyValuePair seq`` () =
            let expected = [| "key1", 1; "key2", 2; "key3", 3 |] |> Array.map KeyValuePair
            let actual: _ array =
                Parse.keyValuePairs Parse.int
                |> Parser.parse """{ "key1": 1, "key2": 2, "key3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not an object`` () =
            let expected = [ "$", [], typeof<KeyValuePair<string, int> array>, "Expected Object, but got Array.", None ]
            let actual =
                Parse.keyValuePairs Parse.int
                |> Parser.parse "[]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse duplicate keys`` () =
            let expected = [ "key1", 5; "key1", 1; "key2", 2; "key3", 3 ] |> List.map KeyValuePair
            let actual =
                Parse.keyValuePairs Parse.int
                |> Parser.parse """{ "key1": 5, "key1": 1, "key2": 2, "key3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [
                "$.key1", [], typeof<int>, "Expected Number, but got String.", Some "\"1\""
                "$.key2", [], typeof<int>, "Expected Number, but got String.", Some "\"2\""
            ]
            let actual =
                Parse.keyValuePairs Parse.int
                |> Parser.parse """{ "key1": "1", "key2": "2", "key3": 3 }"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse an empty object`` () =
            let expected: KeyValuePair<string, int> array = [||]
            let actual =
                Parse.keyValuePairs Parse.int
                |> Parser.parse "{}"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

    module Tuples =

        [<Fact>]
        let ``Should parse object properties as tuple seq`` () =
            let expected = [| "key1", 1; "key2", 2; "key3", 3 |]
            let actual: _ array =
                Parse.tuples Parse.int
                |> Parser.parse """{ "key1": 1, "key2": 2, "key3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not an object`` () =
            let expected = [ "$", [], typeof<(string * int) array>, "Expected Object, but got Array.", None ]
            let actual =
                Parse.tuples Parse.int
                |> Parser.parse "[]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse duplicate keys`` () =
            let expected = seq [ "key1", 5; "key1", 1; "key2", 2; "key3", 3 ]
            let actual =
                Parse.tuples Parse.int
                |> Parser.parse """{ "key1": 5, "key1": 1, "key2": 2, "key3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [
                "$.key1", [], typeof<int>, "Expected Number, but got String.", Some "\"1\""
                "$.key2", [], typeof<int>, "Expected Number, but got String.", Some "\"2\""
            ]
            let actual =
                Parse.tuples Parse.int
                |> Parser.parse """{ "key1": "1", "key2": "2", "key3": 3 }"""
            Expect.parserErrors expected actual

    module Keys =

        [<Fact>]
        let ``Should parse object keys as string seq`` () =
            let expected = [| "key1"; "key2"; "key3" |]
            let actual: _ array =
                Parse.keys
                |> Parser.parse """{ "key1": 1, "key2": 2, "key3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not an object`` () =
            let expected = [ "$", [], typeof<string array>, "Expected Object, but got Array.", None ]
            let actual =
                Parse.keys
                |> Parser.parse "[]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should parse duplicate keys`` () =
            let expected = seq [ "key1"; "key1"; "key2"; "key3" ]
            let actual =
                Parse.keys
                |> Parser.parse """{ "key1": 5, "key1": 1, "key2": 2, "key3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should parse an empty object`` () =
            let expected: string array = [||]
            let actual: _ array =
                Parse.keys
                |> Parser.parse "{}"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

    module Tuple2 =

        [<Fact>]
        let ``Should parse array as tuple of 2`` () =
            let expected = "1", 1
            let actual =
                Parse.tuple2 Parse.string Parse.int
                |> Parser.parse """[ "1", 1 ]"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$[0]", [], typeof<int>, "Expected Number, but got String.", Some "\"1\"" ]
            let actual =
                Parse.tuple2 Parse.int Parse.int
                |> Parser.parse """[ "1", 1 ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when length is invalid`` () =
            let expected = [ "$", [], typeof<(int * int)>, "Expected a tuple of 2, but got 1.", None ]
            let actual =
                Parse.tuple2 Parse.int Parse.int
                |> Parser.parse "[ 1 ]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<(int * int)>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.tuple2 Parse.int Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

    module Tuple3 =

        [<Fact>]
        let ``Should parse array as tuple of 3`` () =
            let expected = "1", 1, 1
            let actual =
                Parse.tuple3 Parse.string Parse.int Parse.int
                |> Parser.parse """[ "1", 1, 1 ]"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$[0]", [], typeof<int>, "Expected Number, but got String.", Some "\"1\"" ]
            let actual =
                Parse.tuple3 Parse.int Parse.int Parse.int
                |> Parser.parse """[ "1", 1, 1 ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when length is invalid`` () =
            let expected = [ "$", [], typeof<(int * int * int)>, "Expected a tuple of 3, but got 2.", None ]
            let actual =
                Parse.tuple3 Parse.int Parse.int Parse.int
                |> Parser.parse "[ 1, 1 ]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<(int * int * int)>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.tuple3 Parse.int Parse.int Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

    module Tuple4 =

        [<Fact>]
        let ``Should parse array as tuple of 4`` () =
            let expected = "1", 1, 1, 1
            let actual =
                Parse.tuple4 Parse.string Parse.int Parse.int Parse.int
                |> Parser.parse """[ "1", 1, 1, 1 ]"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$[0]", [], typeof<int>, "Expected Number, but got String.", Some "\"1\"" ]
            let actual =
                Parse.tuple4 Parse.int Parse.int Parse.int Parse.int
                |> Parser.parse """[ "1", 1, 1, 1 ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when length is invalid`` () =
            let expected = [ "$", [], typeof<(int * int * int * int)>, "Expected a tuple of 4, but got 3.", None ]
            let actual =
                Parse.tuple4 Parse.int Parse.int Parse.int Parse.int
                |> Parser.parse "[ 1, 1, 1 ]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<(int * int * int * int)>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.tuple4 Parse.int Parse.int Parse.int Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

    module Tuple5 =

        [<Fact>]
        let ``Should parse array as tuple of five`` () =
            let expected = "1", 1, 1, 1, 1
            let actual =
                Parse.tuple5 Parse.string Parse.int Parse.int Parse.int Parse.int
                |> Parser.parse """[ "1", 1, 1, 1, 1 ]"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [
                "$[0]", [], typeof<int>, "Expected Number, but got String.", Some "\"1\""
                "$[1]", [], typeof<int>, "Expected Number, but got String.", Some "\"1\""
            ]
            let actual =
                Parse.tuple5 Parse.int Parse.int Parse.int Parse.int Parse.int
                |> Parser.parse """[ "1", "1", 1, 1, 1 ]"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when length is invalid`` () =
            let expected = [ "$", [], typeof<(int * int * int * int * int)>, "Expected a tuple of 5, but got 4.", None ]
            let actual =
                Parse.tuple5 Parse.int Parse.int Parse.int Parse.int Parse.int
                |> Parser.parse "[ 1, 1, 1, 1 ]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<(int * int * int * int * int)>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.tuple5 Parse.int Parse.int Parse.int Parse.int Parse.int
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

    module OneOf =

        type TestDu =
            | A of int * int
            | B of {| Prop: string |}
            | C

        [<Fact>]
        let ``Should parse object as discriminated union`` () =
            let expected = A (1, 2)
            let actual =
                Parse.oneOf "disc" [
                    "a", parser {
                        let! a = Prop.get "prop2" Parse.int
                        let! b = Prop.get "prop3" Parse.int

                        return A (a, b)
                    }
                ]
                |> Parser.parse """{ "disc": "a", "prop2": 1, "prop3": 2 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let a =
                parser {
                    let! a = Prop.get "prop2" Parse.int
                    let! b = Prop.get "prop3" Parse.int

                    return a, b
                }
            let expected = [ "$.prop2", [], typeof<int>, "Expected Number, but got String.", Some "\"1\"" ]
            let actual =
                Parse.oneOf "disc" [ "a", a ]
                |> Parser.parse """{ "disc": "a", "prop2": "1", "prop3": 2 }"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when element is not an object`` () =
            let expected = [ "$", [], typeof<int>, "Expected Object, but got Array.", None ]
            let actual =
                Parse.oneOf "disc" [ "missing", Parse.int ]
                |> Parser.parse "[]"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when discriminator is not matched`` () =
            let expected = [ "$.disc", [], typeof<int>, "Unknown discriminator 'a'.", Some "\"a\"" ]
            let actual =
                Parse.oneOf "disc" [ "missing", Parse.int ]
                |> Parser.parse """{ "disc": "a", "prop2": 1, "prop3": 2 }"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when discriminator is not found`` () =
            let expected = [ "$.missing", [], typeof<string>, "Missing required property.", None ]
            let actual =
                Parse.oneOf "missing" [ "a", Parse.int ]
                |> Parser.parse """{ "disc": "a", "prop2": 1, "prop3": 2 }"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should match discriminator name literally`` () =
            let expected = 1
            let actual =
                Parse.oneOf "meta.type" [ "a", Prop.get "value" Parse.int ]
                |> Parser.parse """{ "meta.type": "a", "value": 1 }"""
                |> Expect.wantOk $"Expected %s{nameof Parse.oneOf} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should not treat discriminator name as a path`` () =
            let expected = [ "$['meta.type']", [], typeof<string>, "Missing required property.", None ]
            let actual =
                Parse.oneOf "meta.type" [ "a", Parse.int ]
                |> Parser.parse """{ "meta": { "type": "a" } }"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when discriminator with period is not matched`` () =
            let expected = [ "$['meta.type']", [], typeof<int>, "Unknown discriminator 'b'.", Some "\"b\"" ]
            let actual =
                Parse.oneOf "meta.type" [ "a", Parse.int ]
                |> Parser.parse """{ "meta.type": "b" }"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when discriminator is not a string`` () =
            let expected = [ "$.type", [], typeof<string>, "Expected String, but got Number.", Some "1" ]
            let actual =
                Parse.oneOf "type" [ "a", Parse.int ]
                |> Parser.parse """{ "type": 1 }"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when name is null`` () =
            let actual () =
                let _:Parser<int> = Parse.oneOf null []
                ()
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.oneOf} to throw." actual

        [<Fact>]
        let ``Should fail when discriminators are empty`` () =
            let actual () =
                let _:Parser<int> = Parse.oneOf "prop" []
                ()
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.oneOf} to throw." actual

        [<Fact>]
        let ``Should fail when a discriminator is null`` () =
            let actual () =
                Parse.oneOf "prop" [ Unchecked.defaultof<string>, Parse.int ]
                |> ignore
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.oneOf} to throw." actual

        [<Fact>]
        let ``Should fail when discriminators are duplicated`` () =
            let actual () =
                Parse.oneOf "prop" [ "a", Parse.int; "a", Parse.int ]
                |> ignore
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.oneOf} to throw." actual

    module Attempt =

        type TestDu =
            | A of int * int
            | B of {| Prop: string |}
            | C

        [<Fact>]
        let ``Should attempt to parse discriminated union`` () =
            let a =
                parser {
                    let! a = Prop.get "prop2" Parse.int
                    let! b = Prop.get "prop3" Parse.int

                    return A (a, b)
                }

            let b =
                parser {
                    let! b = Prop.get "prop" Parse.string

                    return B {| Prop = b |}
                }

            let expected = A (1, 2)
            let actual =
                Parse.attempt [ b; a ]
                |> Parser.parse """{ "prop2": 1, "prop3": 2 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when all parsers fail`` () =
            let parser:Parser<int> = Parser.fail "msg"
            let expected = [ "$", [], typeof<int>, "Tried 3 parsers without success.", None ]
            let actual =
                Parse.attempt [ parser; parser; parser ]
                |> Parser.parse """{ "prop2": 1, "prop3": 2 }"""
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when list is empty`` () =
            let actual () =
                let _:Parser<int> = Parse.attempt []
                ()
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.attempt} to throw." actual

    module Nil =

        [<Fact>]
        let ``Should parse null as default value`` () =
            let expected = 1
            let actual =
                Parse.nil Parse.int 1
                |> Parser.parse "null"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse element as value`` () =
            let expected = 1
            let actual =
                Parse.nil Parse.int 2
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<int>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.nil Parse.int 1
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Option =

        [<Fact>]
        let ``Should parse null as None`` () =
            let expected = None
            let actual =
                Parse.option Parse.int
                |> Parser.parse "null"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse value as Some value`` () =
            let expected = Some 1
            let actual =
                Parse.option Parse.int
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<int>, "Expected an int number.", Some "1.1" ]
            let actual =
                Parse.option Parse.int
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

    module Catch =

        [<Fact>]
        let ``Should parse value as Some value`` () =
            let expected = Some 1
            let actual =
                Parse.catch Parse.int
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should parse error as None`` () =
            let expected = None
            let actual =
                Parse.catch Parse.int
                |> Parser.parse "true"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

    module Refine =

        [<Fact>]
        let ``Should parse refined value`` () =
            let expected = 1
            let actual =
                Parse.refine Parse.int Ok
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when validation fails`` () =
            let parser:Parser<byte> = Parse.refine Parse.byte (fun _ -> Error "msg")
            let expected = [ "$", [], typeof<byte>, "msg", Some "1uy" ]
            let actual =
                parser
                |> Parser.parse "1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<int>, "Expected an int number.", Some "1.1" ]
            let actual =
                Parse.refine Parse.int Ok
                |> Parser.parse "1.1"
            Expect.parserErrors expected actual

    module Verify =

        [<Fact>]
        let ``Should parse verified value`` () =
            let expected = 1
            let actual =
                Parse.verify Parse.int (fun x -> x > 0) "msg"
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when predicate returns false`` () =
            let expected = [ "$", [], typeof<byte>, "msg", Some "1uy" ]
            let actual =
                Parse.verify Parse.byte (fun x -> x = 0uy) "msg"
                |> Parser.parse "1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<int>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.verify Parse.int (fun x -> x > 0) "msg"
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Exact =

        [<Fact>]
        let ``Should parse exact value`` () =
            let expected = ()
            let actual =
                Parse.exact Parse.int 1
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when values are not equal`` () =
            let expected = [ "$", [], typeof<byte>, "Expected 0uy, but got 1uy.", Some "1" ]
            let actual =
                Parse.exact Parse.byte 0uy
                |> Parser.parse "1"
            Expect.parserErrors expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            let expected = [ "$", [], typeof<int>, "Expected Number, but got Bool.", Some "true" ]
            let actual =
                Parse.exact Parse.int 1
                |> Parser.parse "true"
            Expect.parserErrors expected actual

    module Delay =

        module Self =

            type Tree =
                | Leaf of int
                | Branch of Tree * Tree

            let private json =
                """
                    {
                        "type": "branch",
                        "left": { "type": "leaf", "value": 1 },
                        "right": {
                            "type": "branch",
                            "left": { "type": "leaf", "value": 2 },
                            "right": { "type": "leaf", "value": 3 }
                        }
                    }
               """

            [<Fact>]
            let ``Should parse self with recursive parser`` () =
                let rec tree () =
                    Parse.oneOf "type" [
                        "leaf",
                            parser {
                                let! value = Prop.get "value" Parse.int
                                return Leaf value
                            }
                        "branch",
                            parser {
                                let! left = Prop.get "left" (Parse.delay tree)
                                let! right = Prop.get "right" (Parse.delay tree)
                                return Branch (left, right)
                            }
                    ]

                let expected = Branch (Leaf 1, Branch (Leaf 2, Leaf 3))
                let actual =
                    tree ()
                    |> Parser.parse json
                    |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."

                Expect.equal Msg.none expected actual

        module Mutual =

            type Value = {
                Id: string
                Fields: Field array
            }

            and Field = {
                Name: string
                Values: Value array
            }

            [<Fact>]
            let ``Should parse mutually recursive parser`` () =
                let json =
                    """
                        {
                            "id": "root",
                            "fields": [
                                {
                                    "name": "color",
                                    "values": [
                                        {
                                            "id": "red",
                                            "fields": []
                                        },
                                        {
                                            "id": "blue",
                                            "fields": [
                                                {
                                                    "name": "shade",
                                                    "values": [
                                                        { "id": "light", "fields": [] },
                                                        { "id": "dark", "fields": [] }
                                                    ]
                                                }
                                            ]
                                        }
                                    ]
                                },
                                {
                                    "name": "size",
                                    "values": [
                                        { "id": "small", "fields": [] },
                                        { "id": "large", "fields": [] }
                                    ]
                                }
                            ]
                        }
                    """

                let expected =
                    {
                        Id = "root"
                        Fields =
                            [|
                                {
                                    Name = "color"
                                    Values =
                                        [|
                                            {
                                                Id = "red"
                                                Fields = [||]
                                            }
                                            {
                                                Id = "blue"
                                                Fields =
                                                    [|
                                                        {
                                                            Name = "shade"
                                                            Values =
                                                                [|
                                                                    {
                                                                        Id = "light"
                                                                        Fields = [||]
                                                                    }
                                                                    {
                                                                        Id = "dark"
                                                                        Fields = [||]
                                                                    }
                                                                |]
                                                        }
                                                    |]
                                            }
                                        |]
                                }
                                {
                                    Name = "size"
                                    Values =
                                        [|
                                            {
                                                Id = "small"
                                                Fields = [||]
                                            }
                                            {
                                                Id = "large"
                                                Fields = [||]
                                            }
                                        |]
                                }
                            |]
                    }

                let rec valueParser () =
                    parser {
                        let! id = Prop.get "id" Parse.string
                        and! fields = Prop.get "fields" (Parse.array (Parse.delay fieldParser))
                        return { Id = id; Fields = fields }
                    }

                and fieldParser () =
                    parser {
                        let! name = Prop.get "name" Parse.string
                        and! values = Prop.get "values" (Parse.array (Parse.delay valueParser))
                        return { Name = name; Values = values }
                    }

                let actual =
                    valueParser ()
                    |> Parser.parse json
                    |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."

                Expect.equal Msg.none expected actual

    module Kind =

        [<Fact>]
        let ``Should parse element as JsonValueKind`` () =
            let expected = JsonValueKind.Number
            let actual =
                Parse.kind
                |> Parser.parse "1"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

    module Element =

        [<Fact>]
        let ``Should parse element as JsonElement`` () =
            let expected = JsonDocument.Parse("""{ "prop": 1 }""").RootElement
            let actual =
                Parse.element
                |> Parser.parse """{ "prop": 1 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.isTrue Msg.none <| JsonElement.DeepEquals(expected, actual)

    module RawText =

        [<Fact>]
        let ``Should parse element as string`` () =
            let expected = """{ "prop": 1 }"""
            let actual =
                Parse.rawText
                |> Parser.parse """{ "prop": 1 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

    module ArrayLength =

        [<Fact>]
        let ``Should parse array length as int`` () =
            let expected = 3
            let actual =
                Parse.arrayLength
                |> Parser.parse "[ 1, 2, 3 ]"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            let expected = [ "$", [], typeof<int>, "Expected Array, but got Object.", None ]
            let actual =
                Parse.arrayLength
                |> Parser.parse "{}"
            Expect.parserErrors expected actual

    module PropertyCount =

        [<Fact>]
        let ``Should parse object property count as int`` () =
            let expected = 3
            let actual =
                Parse.propertyCount
                |> Parser.parse """{ "prop": 1, "prop2": 2, "prop3": 3 }"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not an object`` () =
            let expected = [ "$", [], typeof<int>, "Expected Object, but got Array.", None ]
            let actual =
                Parse.propertyCount
                |> Parser.parse "[]"
            Expect.parserErrors expected actual