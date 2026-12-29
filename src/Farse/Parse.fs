namespace Farse

open System
open System.Collections.Generic
open System.Diagnostics.CodeAnalysis
open System.Globalization
open System.Net
open System.Net.Mail
open System.Numerics
open System.Runtime.InteropServices
open System.Text.Json
open System.Text.RegularExpressions
open Microsoft.FSharp.Core.CompilerServices

module Parse =

    // Currently only used for numbers.
    let inline private expected<'a> kind =
        $"Expected %s{Type.articleOf<'a>} %s{Type.getName typeof<'a>} %s{kind}."

    let inline private validateFormat (name:string) (format:string) ([<InlineIfLambda>] fn) =
        notNull name "Format was null." format
        notWhitespace name "Format was empty." format
        try fn format |> ignore
        with :? FormatException as exn ->
            raise <| ArgumentException($"Format '%s{format}' was invalid.", name, exn)

    let inline private customError ([<InlineIfLambda>] fn) expectedKind : Parser<'r> =
        Parser (fun element ->
            match expectedKind with
            | IsExpectedKind element -> fn element
            | _ ->
                element
                |> ParseError.expected expectedKind JsonPath.empty typeof<'r>
                |> Error.list
        )

    let inline private stringError ([<InlineIfLambda>] fn) expectedKind : Parser<'r> =
        Parser (fun element ->
            match expectedKind with
            | IsExpectedKind element ->
                match fn element with
                | Ok x -> Ok x
                | Error msg ->
                    element
                    |> ParseError.details msg typeof<'r>
                    |> Error.list
            | _ ->
                element
                |> ParseError.expected expectedKind JsonPath.empty typeof<'r>
                |> Error.list
        )

    let inline private fromTuple ([<InlineIfLambda>] fn) expectedKind : Parser<'r> =
        customError (fun element ->
            match fn element with
            | true, x -> Ok x
            | false, _ ->
                element
                |> ParseError.details (expected<'r> "number") typeof<'r>
                |> Error.list
        ) expectedKind

    /// <summary>Creates a custom <c>Parser</c> for <c>'r</c>.</summary>
    /// <remarks>
    ///     The given <c>fn</c> is not invoked unless the element's kind matches <c>expectedKind</c>.
    ///     Exceptions thrown by <c>fn</c> are caught and returned as an error.
    /// </remarks>
    /// <example>
    /// <code>
    ///     let parser =
    ///         Parse.custom (fun element ->
    ///             let string = element.GetString()
    ///             match InstantPattern.General.Parse(string) with
    ///             | result when result.Success -> Ok result.Value
    ///             | result -> Error result.Exception.Message
    ///         ) ExpectedKind.String
    /// </code>
    /// </example>
    let custom fn expectedKind : Parser<'r> =
        Parser (fun element ->
            match expectedKind with
            | IsExpectedKind element ->
                try
                    match fn element with
                    | Ok x -> Ok x
                    | Error msg ->
                        element
                        |> ParseError.details msg typeof<'r>
                        |> Error.list
                with ex when not (ex :? OutOfMemoryException) ->
                    element
                    |> ParseError.exn ex typeof<'r>
                    |> Error.list
            | _ ->
                element
                |> ParseError.expected expectedKind JsonPath.empty typeof<'r>
                |> Error.list
        )

    // Basic types

    /// <summary>Parses a number as <c>System.Int32</c>.</summary>
    /// <example><code>let! int = "prop" &amp;= Parse.int</code></example>
    let int = fromTuple _.TryGetInt32() ExpectedKind.Number

    /// <summary>Parses a number as <c>System.Int16</c>.</summary>
    /// <example><code>let! int16 = "prop" &amp;= Parse.int16</code></example>
    let int16 = fromTuple _.TryGetInt16() ExpectedKind.Number

    /// <summary>Parses a number as <c>System.Int64</c>.</summary>
    /// <example><code>let! int64 = "prop" &amp;= Parse.int64</code></example>
    let int64 = fromTuple _.TryGetInt64() ExpectedKind.Number

    /// <summary>Parses a number as <c>System.Int128</c>.</summary>
    /// <example><code>let! int128 = "prop" &amp;= Parse.int128</code></example>
    let int128 =
        stringError (fun element ->
            let span = JsonMarshal.GetRawUtf8Value(element)
            match Int128.TryParse(span, NumberStyles.Integer, CultureInfo.InvariantCulture) with
            | true, int128 -> Ok int128
            | _ -> Error <| expected<Int128> "number"
        ) ExpectedKind.Number

    /// <summary>Parses a number as <c>System.UInt16</c>.</summary>
    /// <example><code>let! uint16 = "prop" &amp;= Parse.uint16</code></example>
    let uint16 = fromTuple _.TryGetUInt16() ExpectedKind.Number

    /// <summary>Parses a number as <c>System.UInt32</c>.</summary>
    /// <example><code>let! uint32 = "prop" &amp;= Parse.uint32</code></example>
    let uint32 = fromTuple _.TryGetUInt32() ExpectedKind.Number

    /// <summary>Parses a number as <c>System.UInt64</c>.</summary>
    /// <example><code>let! uint64 = "prop" &amp;= Parse.uint64</code></example>
    let uint64 = fromTuple _.TryGetUInt64() ExpectedKind.Number

    /// <summary>Parses a number as <c>System.UInt128</c>.</summary>
    /// <example><code>let! uint128 = "prop" &amp;= Parse.uint128</code></example>
    let uint128 =
        stringError (fun element ->
            let span = JsonMarshal.GetRawUtf8Value(element)
            match UInt128.TryParse(span, NumberStyles.Integer, CultureInfo.InvariantCulture) with
            | true, uint128 -> Ok uint128
            | _ -> Error <| expected<UInt128> "number"
        ) ExpectedKind.Number

    /// <summary>Parses a number as <c>System.Double</c>.</summary>
    /// <example><code>let! float = "prop" &amp;= Parse.float</code></example>
    let float =
        stringError (fun element ->
            match element.TryGetDouble() with
            | true, float when Double.IsFinite(float) -> Ok float
            | _ -> Error <| expected<float> "number"
        ) ExpectedKind.Number

    /// <summary>Parses a number as <c>System.Single</c>.</summary>
    /// <example><code>let! float32 = "prop" &amp;= Parse.float32</code></example>
    let float32 =
        stringError (fun element ->
            match element.TryGetSingle() with
            | true, float32 when Single.IsFinite(float32) -> Ok float32
            | _ -> Error <| expected<float32> "number"
        ) ExpectedKind.Number

    /// <summary>Parses a number as <c>System.Decimal</c>.</summary>
    /// <example><code>let! decimal = "prop" &amp;= Parse.decimal</code></example>
    let decimal = fromTuple _.TryGetDecimal() ExpectedKind.Number

    /// <summary>Parses a number as <c>System.Byte</c>.</summary>
    /// <example><code>let! byte = "prop" &amp;= Parse.byte</code></example>
    let byte = fromTuple _.TryGetByte() ExpectedKind.Number

    /// <summary>Parses a number as <c>System.SByte</c>.</summary>
    /// <example><code>let! sbyte = "prop" &amp;= Parse.sbyte</code></example>
    let sbyte = fromTuple _.TryGetSByte() ExpectedKind.Number

    /// <summary>Parses a string as <c>System.Char</c>.</summary>
    /// <example><code>let! char = "prop" &amp;= Parse.char</code></example>
    let char =
        stringError (fun element ->
            match element.GetString() |> nonNull with
            | string when string.Length = 1 -> Ok string[0]
            | _ -> Error "Expected a string length of 1."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.String</c>.</summary>
    /// <example><code>let! string = "prop" &amp;= Parse.string</code></example>
    let string = customError (_.GetString() >> nonNull >> Ok) ExpectedKind.String

    /// <summary>Parses a non-empty, non-whitespace string as <c>System.String</c>.</summary>
    /// <example><code>let! string = "prop" &amp;= Parse.stringNonEmpty</code></example>
    let stringNonEmpty =
        stringError (fun element ->
            match element.GetString() |> nonNull with
            | Empty -> Error "Expected a non-empty string."
            | string -> Ok string
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.Numerics.INumber</c>.</summary>
    /// <remarks>
    ///     Accepts a sign, decimal point and exponent, but no whitespace. Floating-point types also accept <c>NaN</c> and <c>Infinity</c>.
    ///     Exponents are not accepted for <c>bigint</c>, as large exponents are very slow to parse.
    /// </remarks>
    /// <example><code>let! int = "prop" &amp;= Parse.stringNumber&lt;int&gt;</code></example>
    let stringNumber<'r when 'r :> INumber<'r>> =
        let numberStyles =
            let style = NumberStyles.AllowLeadingSign ||| NumberStyles.AllowDecimalPoint
            if typeof<'r> = typeof<BigInteger> then style
            else style ||| NumberStyles.AllowExponent

        stringError (fun element ->
            let string = element.GetString()
            match 'r.TryParse(string, numberStyles, CultureInfo.InvariantCulture) with
            | true, number -> Ok number
            | _ -> Error <| expected<'r> "string"
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.String</c> that matches a regular expression.</summary>
    /// <exception cref="System.ArgumentNullException">Thrown when the <c>Regex</c> is <c>null</c>.</exception>
    /// <exception cref="System.Text.RegularExpressions.RegexMatchTimeoutException">Thrown when a time-out occurs.</exception>
    /// <example><code>let! string = "prop" &amp;= Parse.regex regex</code></example>
    let regex (regex:Regex) =
        notNull (nameof regex) "Regex was null." regex
        stringError (fun element ->
            let string = element.GetString() |> nonNull
            if regex.IsMatch(string) then Ok string
            else Error $"Expected the string to match '%s{regex.ToString()}'."
        ) ExpectedKind.String

    /// <summary>Parses a base64 string as <c>System.String</c>.</summary>
    /// <example><code>let! string = "prop" &amp;= Parse.base64String</code></example>
    let base64String =
        stringError (fun element ->
            match element.TryGetBytesFromBase64() with
            | true, _ -> Ok <| nonNull (element.GetString())
            | _ -> Error "Expected a base64 string."
        ) ExpectedKind.String

    /// <summary>Parses a base64 string as <c>System.Byte array</c>.</summary>
    /// <example><code>let! bytes = "prop" &amp;= Parse.base64Bytes</code></example>
    let base64Bytes =
        stringError (fun element ->
            match element.TryGetBytesFromBase64() with
            | true, bytes -> Ok <| nonNull bytes
            | _ -> Error "Expected a base64 string."
        ) ExpectedKind.String

    /// <summary>Parses a number as <c>System.Numerics.BigInteger</c>.</summary>
    /// <example><code>let! bigint = "prop" &amp;= Parse.bigint</code></example>
    let bigint : Parser<bigint> =
        stringError (fun element ->
            let string = element.GetRawText()
            match BigInteger.TryParse(string, NumberStyles.Integer, CultureInfo.InvariantCulture) with
            | true, bigint -> Ok bigint
            | _ -> Error <| expected<bigint> "number"
        ) ExpectedKind.Number

    /// <summary>Parses a number as <c>System.Half</c>.</summary>
    /// <example><code>let! half = "prop" &amp;= Parse.half</code></example>
    let half =
        stringError (fun element ->
            let span = JsonMarshal.GetRawUtf8Value(element)
            match Half.TryParse(span, NumberStyles.Float, CultureInfo.InvariantCulture) with
            | true, half when Half.IsFinite(half) -> Ok half
            | _ -> Error <| expected<Half> "number"
        ) ExpectedKind.Number

    /// <summary>Parses a bool as <c>System.Boolean</c>.</summary>
    /// <example><code>let! bool = "prop" &amp;= Parse.bool</code></example>
    let bool = customError (_.GetBoolean() >> Ok) ExpectedKind.Bool

    /// <summary>Parses a string as <c>System.Guid</c>.</summary>
    /// <example><code>let! guid = "prop" &amp;= Parse.guid</code></example>
    let guid =
        stringError (fun element ->
            match element.TryGetGuid() with
            | true, guid -> Ok guid
            | _ -> Error "Expected a Guid string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.Guid</c> with a specific format.</summary>
    /// <exception cref="System.ArgumentNullException">Thrown when the format is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when the format is empty or invalid.</exception>
    /// <example><code>let! guid = "prop" &amp;= Parse.guidExact "N"</code></example>
    let guidExact ([<StringSyntax("GuidFormat")>] format:string) =
        validateFormat (nameof format) format Guid.Empty.ToString
        stringError (fun element ->
            let string = element.GetString()
            match Guid.TryParseExact(string, format) with
            | true, guid -> Ok guid
            | _ -> Error $"Expected a Guid '%s{format}' string."
        ) ExpectedKind.String

    /// <summary>Parses null as <c>FSharp.Core.Unit</c>.</summary>
    /// <example><code>do! "prop" &amp;= Parse.unit</code></example>
    let unit = customError (ignore >> Ok) ExpectedKind.Null

    /// <summary>Always succeeds and returns <c>FSharp.Core.Unit</c>.</summary>
    /// <example><code>do! "prop" &amp;= Parse.none</code></example>
    let none = Parser.from ()

    // Enums

    let inline private numberEnum<'r, 'e when 'r : enum<'e> and 'e : equality> ([<InlineIfLambda>] fn) =
        let enumType = typeof<'r>
        let defined = enumType |> Enum.GetValuesAsUnderlyingType |> Seq.cast<'e> |> HashSet
        stringError (fun element ->
            match fn element with
            | true, x when defined.Contains(x) -> Ok <| LanguagePrimitives.EnumOfValue<'e, 'r> x
            | true, _ -> Error $"Expected a value of %s{enumType.Name}."
            | _ -> Error <| expected<'e> "number"
        ) ExpectedKind.Number

    /// <summary>Parses a string as an <c>Enum</c> type.</summary>
    /// <remarks>
    ///     Names are matched case-insensitively.
    ///     Numeric strings, such as <c>"1"</c>, are valid if they match a defined value.
    /// </remarks>
    /// <example><code>let! enum = "prop" &amp;= Parse.enum&lt;Enum&gt;</code></example>
    let enum<'r when 'r :> Enum and 'r : struct and 'r : (new: unit -> 'r)> =
        stringError (fun element ->
            let string = element.GetString()
            let enumType = typeof<'r>
            match Enum.TryParse<'r>(string, true) with
            | true, enum when Enum.IsDefined<'r>(enum) -> Ok enum
            | _ -> Error $"Expected a value of %s{enumType.Name}."
        ) ExpectedKind.String

    /// <summary>Parses a number as a <c>System.Int32 enum</c>.</summary>
    /// <example><code>let! enum = "prop" &amp;= Parse.intEnum&lt;Enum&gt;</code></example>
    let intEnum<'r when 'r : enum<int>> =
        numberEnum<'r, int> _.TryGetInt32()

    /// <summary>Parses a number as a <c>System.Int16 enum</c>.</summary>
    /// <example><code>let! enum = "prop" &amp;= Parse.int16Enum&lt;Enum&gt;</code></example>
    let int16Enum<'r when 'r : enum<int16>> =
        numberEnum<'r, int16> _.TryGetInt16()

    /// <summary>Parses a number as a <c>System.Int64 enum</c>.</summary>
    /// <example><code>let! enum = "prop" &amp;= Parse.int64Enum&lt;Enum&gt;</code></example>
    let int64Enum<'r when 'r : enum<int64>> =
        numberEnum<'r, int64> _.TryGetInt64()

    /// <summary>Parses a number as a <c>System.UInt16 enum</c>.</summary>
    /// <example><code>let! enum = "prop" &amp;= Parse.uint16Enum&lt;Enum&gt;</code></example>
    let uint16Enum<'r when 'r : enum<uint16>> =
        numberEnum<'r, uint16> _.TryGetUInt16()

    /// <summary>Parses a number as a <c>System.UInt32 enum</c>.</summary>
    /// <example><code>let! enum = "prop" &amp;= Parse.uint32Enum&lt;Enum&gt;</code></example>
    let uint32Enum<'r when 'r : enum<uint32>> =
        numberEnum<'r, uint32> _.TryGetUInt32()

    /// <summary>Parses a number as a <c>System.UInt64 enum</c>.</summary>
    /// <example><code>let! enum = "prop" &amp;= Parse.uint64Enum&lt;Enum&gt;</code></example>
    let uint64Enum<'r when 'r : enum<uint64>> =
        numberEnum<'r, uint64> _.TryGetUInt64()

    /// <summary>Parses a number as a <c>System.Byte enum</c>.</summary>
    /// <example><code>let! enum = "prop" &amp;= Parse.byteEnum&lt;Enum&gt;</code></example>
    let byteEnum<'r when 'r : enum<byte>> =
        numberEnum<'r, byte> _.TryGetByte()

    /// <summary>Parses a number as a <c>System.SByte enum</c>.</summary>
    /// <example><code>let! enum = "prop" &amp;= Parse.sbyteEnum&lt;Enum&gt;</code></example>
    let sbyteEnum<'r when 'r : enum<sbyte>> =
        numberEnum<'r, sbyte> _.TryGetSByte()

    // Date and time

    /// <summary>Parses a string as <c>System.TimeOnly</c>.</summary>
    /// <example><code>let! timeOnly = "prop" &amp;= Parse.timeOnly</code></example>
    let timeOnly =
        stringError (fun element ->
            let string = element.GetString()
            match TimeOnly.TryParse(string, CultureInfo.InvariantCulture) with
            | true, timeOnly -> Ok timeOnly
            | _ -> Error "Expected a TimeOnly string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.TimeOnly</c> with a specific format.</summary>
    /// <exception cref="System.ArgumentNullException">Thrown when the format is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when the format is empty or invalid.</exception>
    /// <example><code>let! timeOnly = "prop" &amp;= Parse.timeOnlyExact "HH:mm:ss"</code></example>
    let timeOnlyExact ([<StringSyntax("TimeOnlyFormat")>] format:string) =
        validateFormat (nameof format) format (fun x ->
            TimeOnly.MinValue.ToString(x, CultureInfo.InvariantCulture)
        )

        stringError (fun element ->
            let string = element.GetString()
            match TimeOnly.TryParseExact(string, format, CultureInfo.InvariantCulture, DateTimeStyles.None) with
            | true, timeOnly -> Ok timeOnly
            | _ -> Error $"Expected a TimeOnly '%s{format}' string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.TimeSpan</c>.</summary>
    /// <example><code>let! timeSpan = "prop" &amp;= Parse.timeSpan</code></example>
    let timeSpan =
        stringError (fun element ->
            let string = element.GetString()
            match TimeSpan.TryParse(string, CultureInfo.InvariantCulture) with
            | true, timeSpan -> Ok timeSpan
            | _ -> Error "Expected a TimeSpan string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.TimeSpan</c> with a specific format.</summary>
    /// <exception cref="System.ArgumentNullException">Thrown when the format is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when the format is empty or invalid.</exception>
    /// <example><code>let! timeSpan = "prop" &amp;= Parse.timeSpanExact "c"</code></example>
    let timeSpanExact ([<StringSyntax("TimeSpanFormat")>] format:string) =
        validateFormat (nameof format) format (fun x ->
            TimeSpan.MinValue.ToString(x, CultureInfo.InvariantCulture)
        )

        stringError (fun element ->
            let string = element.GetString()
            match TimeSpan.TryParseExact(string, format, CultureInfo.InvariantCulture) with
            | true, timeSpan -> Ok timeSpan
            | _ -> Error $"Expected a TimeSpan '%s{format}' string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.DateOnly</c>.</summary>
    /// <remarks>Expects an <c>ISO 8601</c> string in <c>yyyy-MM-dd</c> format.</remarks>
    /// <example><code>let! dateOnly = "prop" &amp;= Parse.dateOnly</code></example>
    let dateOnly =
        stringError (fun element ->
            let string = element.GetString()
            match DateOnly.TryParseExact(string, "yyyy-MM-dd", CultureInfo.InvariantCulture, DateTimeStyles.None) with
            | true, dateOnly -> Ok dateOnly
            | _ -> Error "Expected a DateOnly 'yyyy-MM-dd' string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.DateOnly</c> with a specific format.</summary>
    /// <exception cref="System.ArgumentNullException">Thrown when the format is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when the format is empty or invalid.</exception>
    /// <example><code>let! dateOnly = "prop" &amp;= Parse.dateOnlyExact "yyyy-MM-dd"</code></example>
    let dateOnlyExact ([<StringSyntax("DateOnlyFormat")>] format:string) =
        validateFormat (nameof format) format (fun x ->
            DateOnly.MinValue.ToString(x, CultureInfo.InvariantCulture)
        )

        stringError (fun element ->
            let string = element.GetString()
            match DateOnly.TryParseExact(string, format, CultureInfo.InvariantCulture, DateTimeStyles.None) with
            | true, dateOnly -> Ok dateOnly
            | _ -> Error $"Expected a DateOnly '%s{format}' string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.DateTime</c> with <c>DateTimeKind.Unspecified</c>.</summary>
    /// <remarks>Expects an <c>ISO 8601</c> string without an offset or <c>Z</c>.</remarks>
    /// <example><code>let! dateTime = "prop" &amp;= Parse.dateTime</code></example>
    let dateTime =
        stringError (fun element ->
            match element.TryGetDateTime() with
            | true, dateTime when dateTime.Kind = DateTimeKind.Unspecified -> Ok dateTime
            | _ -> Error "Expected a local DateTime string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.DateTime</c> with <c>DateTimeKind.Utc</c>.</summary>
    /// <remarks>Expects an <c>ISO 8601</c> string with an offset of <c>+00:00</c> or <c>Z</c>.</remarks>
    /// <example><code>let! dateTime = "prop" &amp;= Parse.dateTimeUtc</code></example>
    let dateTimeUtc =
        stringError (fun element ->
            match element.TryGetDateTime(), element.TryGetDateTimeOffset() with
            | (true, dateTime), (true, offset) when dateTime.Kind <> DateTimeKind.Unspecified && offset.Offset = TimeSpan.Zero -> Ok offset.UtcDateTime
            | _ -> Error "Expected a UTC DateTime string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.DateTime</c> with a specific format and <c>DateTimeKind.Unspecified</c>.</summary>
    /// <remarks>Expects a string without an offset or <c>Z</c>.</remarks>
    /// <exception cref="System.ArgumentNullException">Thrown when the format is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when the format is empty or invalid.</exception>
    /// <example><code>let! dateTime = "prop" &amp;= Parse.dateTimeExact "yyyy-MM-dd HH:mm:ss"</code></example>
    let dateTimeExact ([<StringSyntax("DateTimeFormat")>] format:string) =
        validateFormat (nameof format) format (fun x ->
            DateTime.MinValue.ToString(x, CultureInfo.InvariantCulture)
        )

        stringError (fun element ->
            let string = element.GetString()
            match DateTime.TryParseExact(string, format, CultureInfo.InvariantCulture, DateTimeStyles.None) with
            | true, dateTime when dateTime.Kind = DateTimeKind.Unspecified -> Ok dateTime
            | _ -> Error $"Expected a local DateTime '%s{format}' string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.DateTimeOffset</c>.</summary>
    /// <remarks>Expects an <c>ISO 8601</c> string with an offset or <c>Z</c>.</remarks>
    /// <example><code>let! dateTimeOffset = "prop" &amp;= Parse.dateTimeOffset</code></example>
    let dateTimeOffset =
        stringError (fun element ->
            match element.TryGetDateTime(), element.TryGetDateTimeOffset() with
            | (true, dateTime), (true, offset) when dateTime.Kind <> DateTimeKind.Unspecified -> Ok offset
            | _ -> Error "Expected a DateTimeOffset string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.DateTimeOffset</c> in UTC.</summary>
    /// <remarks>Expects an <c>ISO 8601</c> string with an offset of <c>+00:00</c> or <c>Z</c>.</remarks>
    /// <example><code>let! dateTimeOffset = "prop" &amp;= Parse.dateTimeOffsetUtc</code></example>
    let dateTimeOffsetUtc =
        stringError (fun element ->
            match element.TryGetDateTime(), element.TryGetDateTimeOffset() with
            | (true, dateTime), (true, offset) when dateTime.Kind <> DateTimeKind.Unspecified && offset.Offset = TimeSpan.Zero -> Ok offset
            | _ -> Error "Expected a UTC DateTimeOffset string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.DateTimeOffset</c> with a specific format.</summary>
    /// <remarks>Expects a string with an offset or <c>Z</c>. Use <c>K</c> in the format to match either, or <c>zzz</c> to match only an offset.</remarks>
    /// <exception cref="System.ArgumentNullException">Thrown when the format is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when the format is empty or invalid.</exception>
    /// <example><code>let! dateTimeOffset = "prop" &amp;= Parse.dateTimeOffsetExact "yyyy-MM-ddTHH:mm:ssK"</code></example>
    let dateTimeOffsetExact ([<StringSyntax("DateTimeFormat")>] format:string) =
        validateFormat (nameof format) format
            (fun x -> DateTimeOffset.MinValue.ToString(x, CultureInfo.InvariantCulture))

        stringError (fun element ->
            let string = element.GetString()
            match DateTime.TryParseExact(string, format, CultureInfo.InvariantCulture, DateTimeStyles.AdjustToUniversal),
                  DateTimeOffset.TryParseExact(string, format, CultureInfo.InvariantCulture, DateTimeStyles.None) with
            | (true, dateTime), (true, offset) when dateTime.Kind <> DateTimeKind.Unspecified -> Ok offset
            | _ -> Error $"Expected a DateTimeOffset '%s{format}' string."
        ) ExpectedKind.String

    /// <summary>Parses a number as <c>System.DateTimeOffset</c> from a Unix timestamp in seconds.</summary>
    /// <example><code>let! unixSeconds = "prop" &amp;= Parse.unixSeconds</code></example>
    let unixSeconds =
        stringError (fun element ->
            match element.TryGetInt64() with
            | true, s when s >= -62135596800L && s <= 253402300799L -> Ok <| DateTimeOffset.FromUnixTimeSeconds(s)
            | true, _ -> Error "Unix timestamp was out of range."
            | _ -> Error <| expected<int64> "number"
        ) ExpectedKind.Number

    /// <summary>Parses a number as <c>System.DateTimeOffset</c> from a Unix timestamp in milliseconds.</summary>
    /// <example><code>let! unixMilliseconds = "prop" &amp;= Parse.unixMilliseconds</code></example>
    let unixMilliseconds =
        stringError (fun element ->
            match element.TryGetInt64() with
            | true, ms when ms >= -62135596800000L && ms <= 253402300799999L -> Ok <| DateTimeOffset.FromUnixTimeMilliseconds(ms)
            | true, _ -> Error "Unix timestamp was out of range."
            | _ -> Error <| expected<int64> "number"
        ) ExpectedKind.Number

    // Other

    /// <summary>Parses a string as <c>System.Uri</c> with a specific <c>UriKind</c>.</summary>
    /// <example><code>let! uri = "prop" &amp;= Parse.uri UriKind.Absolute</code></example>
    let uri (kind:UriKind) =
        stringError (fun element ->
            let string = element.GetString() |> nonNull
            match Uri.TryCreate(string, kind) with
            | true, uri -> Ok <| nonNull uri
            | _ -> Error $"Expected a Uri '%O{kind}' string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.Version</c>.</summary>
    /// <example><code>let! version = "prop" &amp;= Parse.version</code></example>
    let version =
        stringError (fun element ->
            let string = element.GetString() |> nonNull
            match Version.TryParse(string) with
            | true, version -> Ok <| nonNull version
            | _ -> Error "Expected a Version string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.Net.IPAddress</c>.</summary>
    /// <example><code>let! ip = "prop" &amp;= Parse.ipAddress</code></example>
    let ipAddress =
        stringError (fun element ->
            let string = element.GetString() |> nonNull
            match IPAddress.TryParse(string) with
            | true, ip -> Ok <| nonNull ip
            | _ -> Error "Expected an IPAddress string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.Net.Mail.MailAddress</c>.</summary>
    /// <example><code>let! email = "prop" &amp;= Parse.mailAddress</code></example>
    let mailAddress =
        stringError (fun element ->
            let string = element.GetString() |> nonNull
            match MailAddress.TryCreate(string) with
            | true, email -> Ok <| nonNull email
            | _ -> Error "Expected a MailAddress string."
        ) ExpectedKind.String

    /// <summary>Parses a string as <c>System.Globalization.RegionInfo</c>.</summary>
    /// <example><code>let! region = "prop" &amp;= Parse.regionInfo</code></example>
    let regionInfo =
        stringError (fun element ->
            let string = element.GetString() |> nonNull
            try Ok <| RegionInfo(string)
            with :? ArgumentException as exn -> Error exn.Message
        ) ExpectedKind.String

    // Sequences

    let inline private parseIndex n (Parser parse) (element:JsonElement) =
        match parse (element.Item n) with
        | Ok x -> Ok x
        | Error errors ->
            errors
            |> List.map (ParseError.withIndex n)
            |> Error

    let inline private arr convert (Parser parse) : Parser<'r> =
        customError (fun element ->
            match element.GetArrayLength() with
            | 0 -> Ok <| convert [||]
            | length ->
                let mutable errors = ListCollector<ParseError>()
                let mutable enumerator = element.EnumerateArray()
                let mutable success = true
                let mutable i = 0

                let items = Array.zeroCreate length

                while enumerator.MoveNext() do
                    match parse enumerator.Current with
                    | Ok x when success -> items[i] <- x
                    | Ok _ -> ()
                    | Error list ->
                        success <- false
                        for error in list do
                            errors.Add(ParseError.withIndex i error)
                    i <- i + 1

                if success
                then Ok <| convert items
                else Error <| errors.Close()
        ) ExpectedKind.Array

    /// <summary>Parses an array as <c>'r Microsoft.FSharp.Core.array</c>.</summary>
    /// <remarks>Ignores null and invalid values.</remarks>
    /// <example><code>let! array = "prop" &amp;= Parse.choose Parse.int</code></example>
    let choose (Parser parse) : Parser<'r array> =
        customError (fun element ->
            let mutable items = Array.zeroCreate (element.GetArrayLength())
            let mutable enumerator = element.EnumerateArray()
            let mutable i = 0

            while enumerator.MoveNext() do
                match parse enumerator.Current with
                | Ok x -> items[i] <- x; i <- i + 1
                | Error _ -> ()

            Array.Resize(&items, i)
            Ok items
        ) ExpectedKind.Array

    /// <summary>Parses an array as <c>'r Microsoft.FSharp.Collections.list</c>.</summary>
    /// <example><code>let! list = "prop" &amp;= Parse.list Parse.int</code></example>
    let list (Parser parse) =
        customError (fun element ->
            match element.GetArrayLength() with
            | 0 -> Ok []
            | _ ->
                let mutable items = ListCollector()
                let mutable errors = ListCollector<ParseError>()
                let mutable enumerator = element.EnumerateArray()
                let mutable success = true
                let mutable i = 0

                while enumerator.MoveNext() do
                    match parse enumerator.Current with
                    | Ok x when success -> items.Add(x)
                    | Ok _ -> ()
                    | Error list ->
                        success <- false
                        for error in list do
                            errors.Add(ParseError.withIndex i error)
                    i <- i + 1

                if success
                then Ok <| items.Close()
                else Error <| errors.Close()
        ) ExpectedKind.Array

    /// <summary>Parses an array as <c>'r Microsoft.FSharp.Core.array</c>.</summary>
    /// <remarks>Returns the underlying <c>array</c> without conversion or copying.</remarks>
    /// <example><code>let! array = "prop" &amp;= Parse.array Parse.int</code></example>
    let array parser = arr id parser

    /// <summary>Parses an array as <c>Microsoft.FSharp.Collections.Set&lt;'r&gt;</c>.</summary>
    /// <example><code>let! set = "prop" &amp;= Parse.set Parse.int</code></example>
    let set parser = arr Set.ofSeq parser

    /// <summary>Parses an array as <c>System.Collections.Generic.HashSet&lt;'r&gt;</c>.</summary>
    /// <example><code>let! hashSet = "prop" &amp;= Parse.hashSet Parse.int</code></example>
    let hashSet (Parser parse) =
        customError (fun element ->
            match element.GetArrayLength() with
            | 0 -> Ok <| HashSet()
            | length ->
                let items = HashSet(length)
                let mutable errors = ListCollector<ParseError>()
                let mutable enumerator = element.EnumerateArray()
                let mutable success = true
                let mutable i = 0

                while enumerator.MoveNext() do
                    match parse enumerator.Current with
                    | Ok x when success -> items.Add(x) |> ignore
                    | Ok _ -> ()
                    | Error list ->
                        success <- false
                        for error in list do
                            errors.Add(ParseError.withIndex i error)
                    i <- i + 1

                if success
                then Ok items
                else Error <| errors.Close()
        ) ExpectedKind.Array

    /// <summary>Parses an array at a specific index.</summary>
    /// <exception cref="System.ArgumentException">Thrown when the index is negative.</exception>
    /// <example><code>let! int = "prop" &amp;= Parse.index 0 Parse.int</code></example>
    let index n parser : Parser<'r> =
        if n < 0 then
            invalidArg (nameof n) "Index was negative."

        customError (fun element ->
            match element.GetArrayLength() with
            | length when n < length -> parseIndex n parser element
            | _ ->
                typeof<'r>
                |> ParseError.index n
                |> Error.list
        ) ExpectedKind.Array

    /// <summary>Parses the first element of an array.</summary>
    /// <example><code>let! int = "prop" &amp;= Parse.first Parse.int</code></example>
    let first parser = index 0 parser

    /// <summary>Parses the last element of an array.</summary>
    /// <example><code>let! int = "prop" &amp;= Parse.last Parse.int</code></example>
    let last parser : Parser<'r> =
        customError (fun element ->
            match element.GetArrayLength() with
            | 0 ->
                typeof<'r>
                |> ParseError.index 0
                |> Error.list
            | length -> parseIndex (length - 1) parser element
        ) ExpectedKind.Array

    // Key/Value

    let inline private keyValue ([<InlineIfLambda>] create) ([<InlineIfLambda>] convert) (Parser parse) : Parser<'r> =
        customError (fun element ->
            match element.GetPropertyCount() with
            | 0 -> Ok <| convert [||]
            | length ->
                let mutable errors = ListCollector<ParseError>()
                let mutable enumerator = element.EnumerateObject()
                let mutable success = true
                let mutable i = 0

                let items = Array.zeroCreate length

                while enumerator.MoveNext() do
                    let name = enumerator.Current.Name
                    match parse enumerator.Current.Value with
                    | Ok x when success -> items[i] <- create (name, x)
                    | Ok _ -> ()
                    | Error list ->
                        success <- false
                        for error in list do
                            errors.Add(ParseError.withProp name error)
                    i <- i + 1

                if success
                then Ok <| convert items
                else Error <| errors.Close()
            ) ExpectedKind.Object

    /// <summary>Parses an object's properties as <c>Microsoft.FSharp.Collections.Map&lt;string, 'r&gt;</c>.</summary>
    /// <remarks>The last occurrence is chosen when duplicate properties exist.</remarks>
    /// <example><code>let! map = "prop" &amp;= Parse.map Parse.int</code></example>
    let map parser = keyValue id Map.ofArray parser

    /// <summary>Parses an object's properties as <c>System.Collections.Generic.IDictionary&lt;string, 'r&gt;</c>.</summary>
    /// <remarks>The last occurrence is chosen when duplicate properties exist.</remarks>
    /// <example><code>let! dict = "prop" &amp;= Parse.dict Parse.int</code></example>
    let dict (Parser parse) =
        customError (fun element ->
            match element.GetPropertyCount() with
            | 0 -> Ok (Dictionary() :> IDictionary<_,_>)
            | length ->
                let items = Dictionary(length)
                let mutable errors = ListCollector<ParseError>()
                let mutable enumerator = element.EnumerateObject()
                let mutable success = true

                while enumerator.MoveNext() do
                    let name = enumerator.Current.Name
                    match parse enumerator.Current.Value with
                    | Ok x when success -> items[name] <- x
                    | Ok _ -> ()
                    | Error list ->
                        success <- false
                        for error in list do
                            errors.Add(ParseError.withProp name error)

                if success
                then Ok (items :> IDictionary<_,_>)
                else Error <| errors.Close()
        ) ExpectedKind.Object

    /// <summary>Parses an object's properties as <c>System.Collections.Generic.KeyValuePair&lt;string, 'r&gt; Microsoft.FSharp.Core.array</c>.</summary>
    /// <remarks>Returns duplicate properties.</remarks>
    /// <example><code>let! keyValuePairs = "prop" &amp;= Parse.keyValuePairs Parse.int</code></example>
    let keyValuePairs parser = keyValue KeyValuePair id parser

    /// <summary>Parses an object's properties as <c>(string * 'r) Microsoft.FSharp.Core.array</c>.</summary>
    /// <remarks>Returns duplicate properties.</remarks>
    /// <example><code>let! tuples = "prop" &amp;= Parse.tuples Parse.int</code></example>
    let tuples parser = keyValue id id parser

    /// <summary>Parses an object's keys as <c>System.String Microsoft.FSharp.Core.array</c>.</summary>
    /// <remarks>Returns duplicate keys.</remarks>
    /// <example><code>let! keys = "prop" &amp;= Parse.keys</code></example>
    let keys = keyValue fst id none

    // Tuples

    let inline private tuple expected ([<InlineIfLambda>] fn) : Parser<'r> =
        customError (fun element ->
            match element.GetArrayLength() with
            | actual when actual = expected -> fn element
            | actual ->
                element
                |> ParseError.details $"Expected a tuple of %i{expected}, but got %i{actual}." typeof<'r>
                |> Error.list
        ) ExpectedKind.Array

    /// <summary>Parses an array with two values as <c>'a * 'b</c>.</summary>
    /// <example><code>let! tuple = "prop" &amp;= Parse.tuple2 Parse.int Parse.string</code></example>
    let tuple2 a b =
        tuple 2 (fun e ->
            result {
                let! a = parseIndex 0 a e
                and! b = parseIndex 1 b e

                return a, b
            }
        )

    /// <summary>Parses an array with three values as <c>'a * 'b * 'c</c>.</summary>
    /// <example><code>let! tuple = "prop" &amp;= Parse.tuple3 Parse.int Parse.string Parse.bool</code></example>
    let tuple3 a b c =
        tuple 3 (fun e ->
            result {
                let! a = parseIndex 0 a e
                and! b = parseIndex 1 b e
                and! c = parseIndex 2 c e

                return a, b, c
            }
        )

    /// <summary>Parses an array with four values as <c>'a * 'b * 'c * 'd</c>.</summary>
    /// <example><code>let! tuple = "prop" &amp;= Parse.tuple4 Parse.int Parse.string Parse.bool Parse.float</code></example>
    let tuple4 a b c d =
        tuple 4 (fun e ->
            result {
                let! a = parseIndex 0 a e
                and! b = parseIndex 1 b e
                and! c = parseIndex 2 c e
                and! d = parseIndex 3 d e

                return a, b, c, d
            }
        )

    /// <summary>Parses an array with five values as <c>'a * 'b * 'c * 'd * 'e</c>.</summary>
    /// <example><code>let! tuple = "prop" &amp;= Parse.tuple5 Parse.int Parse.string Parse.bool Parse.float Parse.int</code></example>
    let tuple5 a b c d e =
        tuple 5 (fun el ->
            result {
                let! a = parseIndex 0 a el
                and! b = parseIndex 1 b el
                and! c = parseIndex 2 c el
                and! d = parseIndex 3 d el
                and! e = parseIndex 4 e el

                return a, b, c, d, e
            }
        )

    // One-of

    /// <summary>Parses an object based on a string discriminator property.</summary>
    /// <exception cref="System.ArgumentNullException">Thrown when the name or a discriminator is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when no parsers are given, or a discriminator is duplicated.</exception>
    /// <example><code>let! x = Parse.oneOf "type" [ "a", a; "b", b ]</code></example>
    let oneOf (name:string) (parsers: (string * Parser<_>) list) : Parser<'r> =
        notNull (nameof name) "Name was null." name
        notEmpty (nameof parsers) "The parser list was empty." parsers

        let name = Key.restore name
        let lookup = Dictionary<string, Parser<'r>>(StringComparer.Ordinal)
        for key, parser in parsers do
            notNull (nameof parsers) "Discriminator was null." key
            if not (lookup.TryAdd(key, parser)) then
                invalidArg (nameof parsers) $"Discriminator '%s{key}' was specified more than once."

        customError (fun (element:JsonElement) ->
            match element.TryGetProperty(name) with
            | false, _ ->
                typeof<string>
                |> ParseError.required (JsonPath.prop name)
                |> Error.list
            | true, disc when not disc.isString ->
                disc
                |> ParseError.expected ExpectedKind.String (JsonPath.prop name) typeof<string>
                |> Error.list
            | true, disc ->
                let value = disc.GetString() |> nonNull
                match lookup.TryGetValue(value) with
                | true, Parser parse -> parse element
                | _ ->
                    disc
                    |> ParseError.prop name $"Unknown discriminator '%s{value}'." typeof<'r>
                    |> Error.list
        ) ExpectedKind.Object

    /// <summary>Parses an element by trying each <c>Parser</c> in order.</summary>
    /// <remarks>Returns on the first success.</remarks>
    /// <exception cref="System.ArgumentException">Thrown when the list of parsers is empty.</exception>
    /// <example><code>let! x = Parse.attempt [ a; b ]</code></example>
    let attempt parsers : Parser<'r> =
        notEmpty (nameof parsers) "The parser list was empty." parsers
        Parser (fun element ->
            let rec loop errors = function
                | [] ->
                    element
                    |> ParseError.details $"Tried %i{errors} parsers without success." typeof<'r>
                    |> Error.list
                | Parser parse :: rest ->
                    match parse element with
                    | Ok x -> Ok x
                    | Error _ -> loop (errors + 1) rest
            loop 0 parsers
        )

    // Misc

    /// <summary>Parses an optional value but returns a default value when null.</summary>
    /// <example><code>let! int = "prop" &amp;= Parse.nil Parse.int 1</code></example>
    let nil (Parser parse) x =
        Parser (fun element ->
            match element.ValueKind with
            | Kind.Null -> Ok x
            | _ -> parse element
        )

    /// <summary>Parses an optional value.</summary>
    /// <example><code>let! int = "prop" &amp;= Parse.option Parse.int</code></example>
    let option (Parser parse) =
        Parser (fun element ->
            match element.ValueKind with
            | Kind.Null -> Ok None
            | _ ->
                match parse element with
                | Ok x -> Ok <| Some x
                | Error e -> Error e
        )

    /// <summary>Catches all parser errors, excluding exceptions.</summary>
    /// <example><code>let! int = "prop" &amp;= Parse.catch Parse.int</code></example>
    let catch (Parser parse) =
        Parser (fun element ->
            match parse element with
            | Ok x -> Ok <| Some x
            | Error _ -> Ok None
        )

    /// <summary>Refines a parsed value.</summary>
    /// <example><code>let! type' = "prop" &amp;= Parse.refine Parse.string Type.fromString</code></example>
    let refine (Parser parse) fn : Parser<'r> =
        Parser (fun element ->
            match parse element with
            | Ok x ->
                match fn x with
                | Ok x -> Ok x
                | Error msg ->
                    typeof<'r>
                    |> ParseError.invalid $"%A{x}" msg
                    |> Error.list
            | Error e -> Error e
        )

    /// <summary>Verifies a parsed value.</summary>
    /// <example><code>let! int = "prop" &amp;= Parse.verify Parse.int (fun x -> x > 0) "message"</code></example>
    let verify (Parser parse) fn msg : Parser<'r> =
        Parser (fun element ->
            match parse element with
            | Ok x when fn x -> Ok x
            | Ok x ->
                typeof<'r>
                |> ParseError.invalid $"%A{x}" msg
                |> Error.list
            | Error e -> Error e
        )

    /// <summary>Parses an exact value and returns <c>FSharp.Core.Unit</c>.</summary>
    /// <example><code>do! "prop" &amp;= Parse.exact Parse.int 1</code></example>
    let exact (Parser parse) (expected:'r) =
        Parser (fun element ->
            match parse element with
            | Ok x when x = expected -> Ok ()
            | Ok x ->
                element
                |> ParseError.details $"Expected %A{expected}, but got %A{x}." typeof<'r>
                |> Error.list
            | Error e -> Error e
        )

    /// <summary>Delays getting a <c>Parser</c> until it runs.</summary>
    /// <remarks>Used for recursive parsers.</remarks>
    /// <example>
    /// <code>
    ///     type Tree =
    ///         | Leaf of int
    ///         | Branch of Tree * Tree
    /// &#160;
    ///     let rec tree () =
    ///         Parse.oneOf "type" [
    ///             "leaf",
    ///                 parser {
    ///                     let! value = "value" &amp;= Parse.int
    ///                     return Leaf value
    ///                 }
    ///             "branch",
    ///                 parser {
    ///                     let! left = "left" &amp;= Parse.delay tree
    ///                     and! right = "right" &amp;= Parse.delay tree
    ///                     return Branch (left, right)
    ///                 }
    ///         ]
    /// </code>
    /// </example>
    let delay fn =
        let parser = lazy (fn ())
        Parser (fun element -> Parser.run element parser.Value)

    // Json

    /// <summary>Parses an element's kind as <c>System.Text.Json.JsonValueKind</c>.</summary>
    /// <example><code>let! jsonValueKind = "prop" &amp;= Parse.kind</code></example>
    let kind = Parser (_.ValueKind >> Ok)

    /// <summary>Parses an element as <c>System.Text.Json.JsonElement</c>.</summary>
    /// <example><code>let! jsonElement = "prop" &amp;= Parse.element</code></example>
    let element = Parser (JsonElement.clone >> Ok)

    /// <summary>Parses an element's raw text as <c>System.String</c>.</summary>
    /// <example><code>let! string = "prop" &amp;= Parse.rawText</code></example>
    let rawText = customError (_.GetRawText() >> Ok) ExpectedKind.Any

    /// <summary>Parses an array's length as <c>System.Int32</c>.</summary>
    /// <example><code>let! int = "prop" &amp;= Parse.arrayLength</code></example>
    let arrayLength = customError (_.GetArrayLength() >> Ok) ExpectedKind.Array

    /// <summary>Parses an object's property count as <c>System.Int32</c>.</summary>
    /// <example><code>let! int = "prop" &amp;= Parse.propertyCount</code></example>
    let propertyCount = customError (_.GetPropertyCount() >> Ok) ExpectedKind.Object