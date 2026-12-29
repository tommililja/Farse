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
        let ``Should parse with value with custom parser when ExpectedKind is Any`` () =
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
            Parse.custom (fun element ->
                match element.TryGetInt32() with
                | true, x -> Ok x
                | _ -> Error "Invalid value."
            ) ExpectedKind.Number
            |> Parser.parse "true"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            Parse.custom (fun element ->
                match element.TryGetInt32() with
                | true, x -> Ok x
                | _ -> Error "Invalid value."
            ) ExpectedKind.Number
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when a exception is thrown`` () =
            Parse.custom (_.GetString() >> Ok) ExpectedKind.Number
            |> Parser.parse "1"
            |> Expect.parserError

        [<Fact>]
        let ``Should not catch OutOfMemoryException`` () =
            let parser:Parser<int> = Parse.custom (fun _ -> raise (OutOfMemoryException())) ExpectedKind.Number
            Expect.throwsT<OutOfMemoryException> $"Expected %s{nameof Parse.custom} to throw." (fun () ->
                parser
                |> Parser.parse "1"
                |> ignore
            )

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
            Parse.int
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.int
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.int16
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.int16
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.int64
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.int64
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.int128
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value has a fractional part`` () =
            Parse.int128
            |> Parser.parse "1.234"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.int128
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.uint16
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.uint16
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.uint32
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.uint32
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.uint64
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.uint64
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.uint128
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value has a fractional part`` () =
            Parse.uint128
            |> Parser.parse "1.234"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.uint128
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.float
            |> Parser.parse "1e400"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.float
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.float32
            |> Parser.parse "1e40"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.float32
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.decimal
            |> Parser.parse "1e999"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.decimal
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.byte
            |> Parser.parse "256"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.byte
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.sbyte
            |> Parser.parse "128"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when value is not a number`` () =
            Parse.sbyte
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.char
            |> Parser.parse "\"ab\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.char
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.string
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.stringNonEmpty
            |> Parser.parse "\"\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when string is whitespace`` () =
            Parse.stringNonEmpty
            |> Parser.parse "\"  \""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.stringNonEmpty
            |> Parser.parse "1"
            |> Expect.parserError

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
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.regex} to throw." (fun () ->
                Parse.regex null
                |> ignore
            )

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.regex regex
            |> Parser.parse "1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when regex does not match`` () =
            Parse.regex regex
            |> Parser.parse "\"abc\""
            |> Expect.parserError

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
            Parse.stringNumber<int>
            |> Parser.parse "\"a\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when a bigint string has a fractional part`` () =
            Parse.stringNumber<bigint>
            |> Parser.parse "\"1.234\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when a bigint string has an exponent`` () =
            Parse.stringNumber<bigint>
            |> Parser.parse "\"1e3\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when an int string has a fractional part`` () =
            Parse.stringNumber<int>
            |> Parser.parse "\"1.234\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.stringNumber<int>
            |> Parser.parse "1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when string has whitespace`` () =
            Parse.stringNumber<int>
            |> Parser.parse "\" 42 \""
            |> Expect.parserError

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
            Parse.base64String
            |> Parser.parse "1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.base64String
            |> Parser.parse "\"abc\""
            |> Expect.parserError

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
            Parse.base64Bytes
            |> Parser.parse "1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.base64Bytes
            |> Parser.parse "\"abc\""
            |> Expect.parserError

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
            Parse.bigint
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.bigint
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.half
            |> Parser.parse "999999"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when number is below the range`` () =
            Parse.half
            |> Parser.parse "-999999"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when number is just above the maximum`` () =
            Parse.half
            |> Parser.parse "65536"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.half
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.bool
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.guid
            |> Parser.parse "\"invalid\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.guid
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.guidExact "N"
            |> Parser.parse "\"1732f607-fc13-4ed3-a54e-7851343278a5\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when format is null`` () =
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.guidExact} to throw." (fun () ->
                Parse.guidExact null
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is empty`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.guidExact} to throw." (fun () ->
                Parse.guidExact String.Empty
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.guidExact} to throw." (fun () ->
                Parse.guidExact "Q"
                |> ignore
            )

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.guidExact "N"
            |> Parser.parse "1"
            |> Expect.parserError

    module Unit =

        [<Fact>]
        let ``Should parse null as unit`` () =
            let expected = ()
            let actual =
                Parse.unit
                |> Parser.parse "null"
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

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
        let ``Should parse number as string enum`` () =
            let expected = StringEnum.A
            let actual =
                Parse.enum
                |> Parser.parse "\"A\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when value is invalid`` () =
            Parse.enum<StringEnum>
            |> Parser.parse "\"B\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.enum<StringEnum>
            |> Parser.parse "true"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when numeric string is not defined`` () =
            Parse.enum<StringEnum>
            |> Parser.parse "\"1\""
            |> Expect.parserError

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
            Parse.intEnum<IntEnum>
            |> Parser.parse "2"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.intEnum<IntEnum>
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.intEnum<IntEnum>
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.intEnum<SparseEnum>
            |> Parser.parse "4"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when flags are combined`` () =
            Parse.intEnum<FlagsIntEnum>
            |> Parser.parse "3"
            |> Expect.parserError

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
            Parse.int16Enum<Int16Enum>
            |> Parser.parse "2"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.int16Enum<Int16Enum>
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.int16Enum<Int16Enum>
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.int64Enum<Int64Enum>
            |> Parser.parse "2"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.int64Enum<Int64Enum>
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.int64Enum<Int64Enum>
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.uint16Enum<UInt16Enum>
            |> Parser.parse "2"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.uint16Enum<UInt16Enum>
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.uint16Enum<UInt16Enum>
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.uint32Enum<UInt32Enum>
            |> Parser.parse "2"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.uint32Enum<UInt32Enum>
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.uint32Enum<UInt32Enum>
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.uint64Enum<UInt64Enum>
            |> Parser.parse "2"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.uint64Enum<UInt64Enum>
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.uint64Enum<UInt64Enum>
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.byteEnum<ByteEnum>
            |> Parser.parse "2"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.byteEnum<ByteEnum>
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.byteEnum<ByteEnum>
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.sbyteEnum<SByteEnum>
            |> Parser.parse "2"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.sbyteEnum<SByteEnum>
            |> Parser.parse "1.1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.sbyteEnum<SByteEnum>
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.timeOnly
            |> Parser.parse "\"17:2845\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.timeOnly
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.timeOnlyExact "HH:mm:ss"
            |> Parser.parse "\"172845\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when format is null`` () =
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.timeOnlyExact} to throw." (fun () ->
                Parse.timeOnlyExact null
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is empty`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.timeOnlyExact} to throw." (fun () ->
                Parse.timeOnlyExact String.Empty
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.timeOnlyExact} to throw." (fun () ->
                Parse.timeOnlyExact "Q"
                |> ignore
            )

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.timeOnlyExact "HHmmss"
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.timeOnly
            |> Parser.parse "\"1:2345\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.timeSpan
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.timeSpanExact "hhmmss"
            |> Parser.parse "\"01:23:45\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when format is null`` () =
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.timeSpanExact} to throw." (fun () ->
                Parse.timeSpanExact null
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is empty`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.timeSpanExact} to throw." (fun () ->
                Parse.timeSpanExact String.Empty
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.timeSpanExact} to throw." (fun () ->
                Parse.timeSpanExact "Q"
                |> ignore
            )

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.timeSpanExact @"hh\mm\ss"
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.dateOnly
            |> Parser.parse "\"01/01/2001\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.dateOnly
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.dateOnlyExact "yyyyMMdd"
            |> Parser.parse "\"2025-05-13\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when format is null`` () =
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.dateOnlyExact} to throw." (fun () ->
                Parse.dateOnlyExact null
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is empty`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateOnlyExact} to throw." (fun () ->
                Parse.dateOnlyExact String.Empty
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateOnlyExact} to throw." (fun () ->
                Parse.dateOnlyExact "Q"
                |> ignore
            )

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.dateOnlyExact "yyyyMMdd"
            |> Parser.parse "1"
            |> Expect.parserError

    module DateTime =

        [<Fact>]
        let ``Should parse string as DateTime`` () =
            let expected = DateTime(2025, 5, 13, 17, 28, 45)
            let actual =
                Parse.dateTime
                |> Parser.parse "\"2025-05-13T17:28:45\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none DateTimeKind.Unspecified actual.Kind
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when string ends with Z`` () =
            Parse.dateTime
            |> Parser.parse "\"2025-05-13T17:28:45Z\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when string has a zero offset`` () =
            Parse.dateTime
            |> Parser.parse "\"2025-05-13T17:28:45+00:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when string has a positive offset`` () =
            Parse.dateTime
            |> Parser.parse "\"2025-05-13T17:28:45+02:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when string has a negative offset`` () =
            Parse.dateTime
            |> Parser.parse "\"2025-05-13T17:28:45-05:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.dateTime
            |> Parser.parse "\"2025-05-13T172845\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.dateTime
            |> Parser.parse "1"
            |> Expect.parserError

    module DateTimeUtc =

        [<Fact>]
        let ``Should parse string ending in Z as DateTime UTC`` () =
            let expected = DateTime(2025, 5, 25, 10, 0, 0, DateTimeKind.Utc)
            let actual =
                Parse.dateTimeUtc
                |> Parser.parse "\"2025-05-25T10:00:00Z\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none DateTimeKind.Utc actual.Kind

        [<Fact>]
        let ``Should parse string with a zero offset as DateTime UTC`` () =
            let expected = DateTime(2025, 5, 25, 10, 0, 0, DateTimeKind.Utc)
            let actual =
                Parse.dateTimeUtc
                |> Parser.parse "\"2025-05-25T10:00:00+00:00\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none DateTimeKind.Utc actual.Kind

        [<Fact>]
        let ``Should fail when string has a positive offset`` () =
            Parse.dateTimeUtc
            |> Parser.parse "\"2025-05-25T12:00:00+02:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when string has a negative offset`` () =
            Parse.dateTimeUtc
            |> Parser.parse "\"2025-05-25T05:00:00-05:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when string has no offset`` () =
            Parse.dateTimeUtc
            |> Parser.parse "\"2025-05-25T10:00:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.dateTimeUtc
            |> Parser.parse "\"2025-05-25100000\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.dateTimeUtc
            |> Parser.parse "1"
            |> Expect.parserError

    module DateTimeExact =

        [<Fact>]
        let ``Should parse string as DateTime`` () =
            let expected = DateTime(2025, 5, 13, 17, 28, 45)
            let actual =
                Parse.dateTimeExact "yyyy-MM-dd HH:mm:ss"
                |> Parser.parse "\"2025-05-13 17:28:45\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none DateTimeKind.Unspecified actual.Kind

        [<Fact>]
        let ``Should parse string without offset when format allows an offset`` () =
            let expected = DateTime(2025, 5, 13, 17, 28, 45)
            let actual =
                Parse.dateTimeExact "yyyy-MM-ddTHH:mm:ssK"
                |> Parser.parse "\"2025-05-13T17:28:45\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none DateTimeKind.Unspecified actual.Kind

        [<Fact>]
        let ``Should fail when string ends with Z`` () =
            Parse.dateTimeExact "yyyy-MM-ddTHH:mm:ssK"
            |> Parser.parse "\"2025-05-13T17:28:45Z\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when string has an offset`` () =
            Parse.dateTimeExact "yyyy-MM-ddTHH:mm:ssK"
            |> Parser.parse "\"2025-05-13T17:28:45+02:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when format requires an offset`` () =
            Parse.dateTimeExact "yyyy-MM-dd HH:mm:ss zzz"
            |> Parser.parse "\"2025-05-13 17:28:45 +02:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when format is incorrect`` () =
            Parse.dateTimeExact "yyyy-MM-dd HH:mm:ss"
            |> Parser.parse "\"2025-05-13T17:28:45\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when format is null`` () =
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.dateTimeExact} to throw." (fun () ->
                Parse.dateTimeExact null
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is empty`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateTimeExact} to throw." (fun () ->
                Parse.dateTimeExact String.Empty
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateTimeExact} to throw." (fun () ->
                Parse.dateTimeExact "Q"
                |> ignore
            )

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.dateTimeExact "yyyy-MM-dd HH:mm:ss"
            |> Parser.parse "1"
            |> Expect.parserError

    module DateTimeOffset =

        [<Fact>]
        let ``Should parse string with a positive offset as DateTimeOffset`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.FromHours 2.0)
            let actual =
                Parse.dateTimeOffset
                |> Parser.parse "\"2025-05-13T17:28:45+02:00\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none expected.Offset actual.Offset

        [<Fact>]
        let ``Should parse string with a negative offset as DateTimeOffset`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.FromHours -5.0)
            let actual =
                Parse.dateTimeOffset
                |> Parser.parse "\"2025-05-13T17:28:45-05:00\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none expected.Offset actual.Offset

        [<Fact>]
        let ``Should parse string ending in Z as DateTimeOffset`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.Zero)
            let actual =
                Parse.dateTimeOffset
                |> Parser.parse "\"2025-05-13T17:28:45Z\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none expected.Offset actual.Offset

        [<Fact>]
        let ``Should fail when string has no offset`` () =
            Parse.dateTimeOffset
            |> Parser.parse "\"2025-05-13T17:28:45\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.dateTimeOffset
            |> Parser.parse "\"2025-05-13T172845\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.dateTimeOffset
            |> Parser.parse "1"
            |> Expect.parserError

    module DateTimeOffsetUtc =

        [<Fact>]
        let ``Should parse string ending in Z as DateTimeOffset UTC`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.Zero)
            let actual =
                Parse.dateTimeOffsetUtc
                |> Parser.parse "\"2025-05-13T17:28:45Z\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none TimeSpan.Zero actual.Offset

        [<Fact>]
        let ``Should parse string with a zero offset as DateTimeOffset UTC`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.Zero)
            let actual =
                Parse.dateTimeOffsetUtc
                |> Parser.parse "\"2025-05-13T17:28:45+00:00\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none TimeSpan.Zero actual.Offset

        [<Fact>]
        let ``Should fail when string has a positive offset`` () =
            Parse.dateTimeOffsetUtc
            |> Parser.parse "\"2025-05-13T17:28:45+02:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when string has a negative offset`` () =
            Parse.dateTimeOffsetUtc
            |> Parser.parse "\"2025-05-13T17:28:45-05:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when string has no offset`` () =
            Parse.dateTimeOffsetUtc
            |> Parser.parse "\"2025-05-13T17:28:45\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.dateTimeOffsetUtc
            |> Parser.parse "\"2025-05-13T172845\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.dateTimeOffsetUtc
            |> Parser.parse "1"
            |> Expect.parserError

    module DateTimeOffsetExact =

        [<Fact>]
        let ``Should parse string as DateTimeOffset`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.FromHours 2.0)
            let actual =
                Parse.dateTimeOffsetExact "yyyy-MM-dd HH:mm:ss zzz"
                |> Parser.parse "\"2025-05-13 17:28:45 +02:00\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none expected.Offset actual.Offset

        [<Fact>]
        let ``Should parse string ending in Z as DateTimeOffset`` () =
            let expected = DateTimeOffset(2025, 5, 13, 17, 28, 45, TimeSpan.Zero)
            let actual =
                Parse.dateTimeOffsetExact "yyyy-MM-ddTHH:mm:ssK"
                |> Parser.parse "\"2025-05-13T17:28:45Z\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual
            Expect.equal Msg.none expected.Offset actual.Offset

        [<Fact>]
        let ``Should fail when string has no offset`` () =
            Parse.dateTimeOffsetExact "yyyy-MM-ddTHH:mm:ssK"
            |> Parser.parse "\"2025-05-13T17:28:45\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when format has no offset`` () =
            Parse.dateTimeOffsetExact "yyyy-MM-dd HH:mm:ss"
            |> Parser.parse "\"2025-05-13 17:28:45\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when format is incorrect`` () =
            Parse.dateTimeOffsetExact "yyyy-MM-dd HH:mm:ss zzz"
            |> Parser.parse "\"2025-05-13T17:28:45+02:00\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when format is null`` () =
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.dateTimeOffsetExact} to throw." (fun () ->
                Parse.dateTimeOffsetExact null
                |> ignore
            )
        [<Fact>]
        let ``Should fail when format is empty`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateTimeOffsetExact} to throw." (fun () ->
                Parse.dateTimeOffsetExact String.Empty
                |> ignore
            )

        [<Fact>]
        let ``Should fail when format is invalid`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.dateTimeOffsetExact} to throw." (fun () ->
                Parse.dateTimeOffsetExact "Q"
                |> ignore
            )

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.dateTimeOffsetExact "yyyy-MM-dd HH:mm:ss zzz"
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.unixSeconds
            |> Parser.parse "100.5"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when timestamp is out of range`` () =
            Parse.unixSeconds
            |> Parser.parse "99999999999999"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.unixSeconds
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.unixMilliseconds
            |> Parser.parse "100.5"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when timestamp is out of range`` () =
            Parse.unixMilliseconds
            |> Parser.parse "99999999999999999"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a number`` () =
            Parse.unixMilliseconds
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.uri UriKind.Absolute
            |> Parser.parse "\"123\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.uri UriKind.Absolute
            |> Parser.parse "true"
            |> Expect.parserError

    module Version =

        [<Fact>]
        let ``Should parse string as Uri`` () =
            let expected = Version(1, 2)
            let actual =
                Parse.version
                |> Parser.parse "\"1.2\""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.equal Msg.none expected actual

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.version
            |> Parser.parse "\"1\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.version
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.ipAddress
            |> Parser.parse "\"true\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.ipAddress
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.mailAddress
            |> Parser.parse "\"test\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.mailAddress
            |> Parser.parse "1"
            |> Expect.parserError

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
            Parse.regionInfo
            |> Parser.parse "\"abc\""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not a string`` () =
            Parse.regionInfo
            |> Parser.parse "1"
            |> Expect.parserError

    module Choose =

        [<Fact>]
        let ``Should parse array as value array`` () =
            let expected = seq [ 1; 2; 3; ]
            let actual: _ array =
                Parse.choose Parse.int
                |> Parser.parse """[ 1, null, 2, 3, "4" ]"""
                |> Expect.wantOk $"Expected %s{nameof Parser.parse} to succeed."
            Expect.sequenceEqual Msg.none expected actual

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.choose Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.list Parse.int
            |> Parser.parse """[ "1", "2", "3" ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.list Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.array Parse.int
            |> Parser.parse """[ "1", "2", "3" ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.array Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.set Parse.int
            |> Parser.parse """[ "1", "2", "3" ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.set Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.hashSet Parse.int
            |> Parser.parse """[ "1", "2", "3" ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.hashSet Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.index 3 Parse.int
            |> Parser.parse "[ 1, 2, 3 ]"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when index is negative`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.index} to throw." (fun () ->
                Parse.index -1 Parse.int
                |> ignore
            )

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.index 1 Parse.int
            |> Parser.parse """[ 1, "2", 3 ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.index 1 Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.first Parse.int
            |> Parser.parse "[]"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.first Parse.int
            |> Parser.parse """[ "1", 2, 3 ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.first Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.last Parse.int
            |> Parser.parse "[]"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.last Parse.int
            |> Parser.parse """[ 1, 2, "3" ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.last Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.map Parse.int
            |> Parser.parse "[]"
            |> Expect.parserError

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
            Parse.map Parse.int
            |> Parser.parse """{ "key1": "1", "key2": "2", "key3": 3 }"""
            |> Expect.parserError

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
            Parse.dict Parse.int
            |> Parser.parse "[]"
            |> Expect.parserError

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
            Parse.dict Parse.int
            |> Parser.parse """{ "key1": "1", "key2": "2", "key3": 3 }"""
            |> Expect.parserError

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
            Parse.keyValuePairs Parse.int
            |> Parser.parse "[]"
            |> Expect.parserError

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
            Parse.keyValuePairs Parse.int
            |> Parser.parse """{ "key1": "1", "key2": "2", "key3": 3 }"""
            |> Expect.parserError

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
            Parse.tuples Parse.int
            |> Parser.parse "[]"
            |> Expect.parserError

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
            Parse.tuples Parse.int
            |> Parser.parse """{ "key1": "1", "key2": "2", "key3": 3 }"""
            |> Expect.parserError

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
            Parse.keys
            |> Parser.parse "[]"
            |> Expect.parserError

        [<Fact>]
        let ``Should parse duplicate keys`` () =
            let expected = seq [ "key1"; "key1"; "key2"; "key3" ]
            let actual =
                Parse.keys
                |> Parser.parse """{ "key1": 5, "key1": 1, "key2": 2, "key3": 3 }"""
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
            Parse.tuple2 Parse.int Parse.int
            |> Parser.parse """[ "1", 1, 1 ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when length is invalid`` () =
            Parse.tuple2 Parse.int Parse.int
            |> Parser.parse "[ 1 ]"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.tuple2 Parse.int Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.tuple3 Parse.int Parse.int Parse.int
            |> Parser.parse """[ "1", 1, 1, 1 ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when length is invalid`` () =
            Parse.tuple3 Parse.int Parse.int Parse.int
            |> Parser.parse "[ 1, 1 ]"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.tuple3 Parse.int Parse.int Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.tuple4 Parse.int Parse.int Parse.int Parse.int
            |> Parser.parse """[ "1", 1, 1, 1 ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when length is invalid`` () =
            Parse.tuple4 Parse.int Parse.int Parse.int Parse.int
            |> Parser.parse "[ 1, 1, 1 ]"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.tuple4 Parse.int Parse.int Parse.int Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.tuple5 Parse.int Parse.int Parse.int Parse.int Parse.int
            |> Parser.parse """[ "1", "1", 1, 1, 1 ]"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when length is invalid`` () =
            Parse.tuple5 Parse.int Parse.int Parse.int Parse.int Parse.int
            |> Parser.parse "[ 1, 1, 1, 1 ]"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an array`` () =
            Parse.tuple5 Parse.int Parse.int Parse.int Parse.int Parse.int
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.oneOf "disc" [ "a", a ]
            |> Parser.parse """{ "disc": "a", "prop2": "1", "prop3": 2 }"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when element is not an object`` () =
            Parse.oneOf "disc" [ "missing", Parse.int ]
            |> Parser.parse "[]"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when discriminator is not matched`` () =
            Parse.oneOf "disc" [ "missing", Parse.int ]
            |> Parser.parse """{ "disc": "a", "prop2": 1, "prop3": 2 }"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when discriminator is not found`` () =
            Parse.oneOf "missing" [ "a", Parse.int ]
            |> Parser.parse """{ "disc": "a", "prop2": 1, "prop3": 2 }"""
            |> Expect.parserError

        [<Fact>]
        let ``Should match discriminator name literally`` () =
            Parse.oneOf "meta.type" [ "a", Prop.get "value" Parse.int ]
            |> Parser.parse """{ "meta.type": "a", "value": 1 }"""
            |> Expect.wantOk $"Expected %s{nameof Parse.oneOf} to succeed."
            |> Expect.equal Msg.none 1

        [<Fact>]
        let ``Should not treat discriminator name as a path`` () =
            Parse.oneOf "meta.type" [ "a", Parse.int ]
            |> Parser.parse """{ "meta": { "type": "a" } }"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when discriminator with period is not matched`` () =
            Parse.oneOf "meta.type" [ "a", Parse.int ]
            |> Parser.parse """{ "meta.type": "b" }"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when discriminator is not a string`` () =
            Parse.oneOf "type" [ "a", Parse.int ]
            |> Parser.parse """{ "type": 1 }"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when name is null`` () =
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.oneOf} to throw." (fun () ->
                let _:Parser<int> = Parse.oneOf null []
                ()
            )

        [<Fact>]
        let ``Should fail when discriminators are empty`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.oneOf} to throw." (fun () ->
                let _:Parser<int> = Parse.oneOf "prop" []
                ()
            )

        [<Fact>]
        let ``Should fail when a discriminator is null`` () =
            Expect.throwsT<ArgumentNullException> $"Expected %s{nameof Parse.oneOf} to throw." (fun () ->
                Parse.oneOf "prop" [ Unchecked.defaultof<string>, Parse.int ]
                |> ignore
            )

        [<Fact>]
        let ``Should fail when discriminators are duplicated`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.oneOf} to throw." (fun () ->
                Parse.oneOf "prop" [ "a", Parse.int; "a", Parse.int ]
                |> ignore
            )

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
            Parse.attempt [ parser; parser; parser ]
            |> Parser.parse """{ "prop2": 1, "prop3": 2 }"""
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when list is empty`` () =
            Expect.throwsT<ArgumentException> $"Expected %s{nameof Parse.attempt} to throw." (fun () ->
                let _:Parser<int> = Parse.attempt []
                ()
            )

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
            Parse.option Parse.int
            |> Parser.parse "1.1"
            |> Expect.parserError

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
            parser
            |> Parser.parse "1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.refine Parse.int Ok
            |> Parser.parse "1.1"
            |> Expect.parserError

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
            Parse.verify Parse.byte (fun x -> x = 0uy) "msg"
            |> Parser.parse "1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.verify Parse.int (fun x -> x > 0) "msg"
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.exact Parse.byte 0uy
            |> Parser.parse "1"
            |> Expect.parserError

        [<Fact>]
        let ``Should fail when parsing fails`` () =
            Parse.exact Parse.int 1
            |> Parser.parse "true"
            |> Expect.parserError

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
            Parse.arrayLength
            |> Parser.parse "{}"
            |> Expect.parserError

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
            Parse.propertyCount
            |> Parser.parse "[]"
            |> Expect.parserError