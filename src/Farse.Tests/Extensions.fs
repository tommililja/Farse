namespace Farse.Tests

open System
open System.Buffers
open System.IO
open System.Text
open System.Text.Json
open Expecto.Flip
open NodaTime.Text
open Farse

module Expect =

    let private normalize (value:String) =
        value.Split('\n')
        |> Array.map _.TrimEnd()
        |> String.concat "\n"

    let private unindent (value:String) =
        match normalize value with
        | value when value.StartsWith('\n') ->
            let lines = value.Split('\n') |> Array.tail
            let lines =
                if String.IsNullOrWhiteSpace(Array.last lines)
                then lines[ .. lines.Length - 2 ]
                else lines
            let indent =
                lines
                |> Array.filter (String.IsNullOrWhiteSpace >> not)
                |> Array.map (fun line -> line.Length - line.TrimStart(' ').Length)
                |> Array.min
            lines
            |> Array.map (fun line -> line.Substring(Math.Min(indent, line.Length)))
            |> String.concat "\n"
        | _ -> value

    let private equalText message expected actual =
        actual
        |> normalize
        |> Expect.equal message (unindent expected)

    let stringEqual expected actual =
        equalText "Expected strings to match." expected actual

    let parserErrors expected result =
        match result with
        | Error (ParserError.Errors errors) ->
            errors
            |> List.map (fun e -> JsonPath.asString e.Path, e.Contexts, e.Type, e.Details, e.Value)
            |> Expect.equal "Expected parser errors to match." expected
        | Error (ParserError.Json exn) -> failwith $"Expected parser errors, but got invalid JSON: %s{exn.Message}"
        | Ok _ -> failwith "Expected parser to fail."

    let parserErrorMessage expected result =
        result
        |> Result.mapError ParserError.asString
        |> Expect.wantError "Expected parser to fail."
        |> equalText "Expected parser error messages to match." expected

    let invalidJson expected result =
        match result with
        | Error (ParserError.Json exn) ->
            exn.Message
            |> Expect.equal "Expected JSON error messages to match." expected
        | Error (ParserError.Errors _ as error) -> failwith $"Expected invalid JSON, but got parser errors: %s{ParserError.asString error}"
        | Ok _ -> failwith "Expected parser to fail."

module JsonElement =

    let parse (json:string) =
        use document = JsonDocument.Parse(json)
        document.RootElement.Clone()

module Msg =

    let none = String.Empty

module MemoryStream =

    let ofString (string:string) =
        let bytes = Encoding.UTF8.GetBytes(string)
        new MemoryStream(bytes)

    let ofBytes (bytes:byte array) =
        new MemoryStream(bytes)

module String =

    let ofBytes (bytes:byte array) =
        Encoding.UTF8.GetString(bytes)

    let asBytes (string:string) =
        Encoding.UTF8.GetBytes(string)

module Instant =

    let asString = InstantPattern.General.Format

module ReadOnlyMemory =

    let ofString (json:string) =
        json
        |> String.asBytes
        |> ReadOnlyMemory<byte>

    let ofBytes (bytes:byte array) =
        ReadOnlyMemory<byte>(bytes)

module ReadOnlySequence =

    let ofString (json:string) =
        json
        |> String.asBytes
        |> ReadOnlySequence<byte>

    let ofBytes (bytes:byte array) =
        ReadOnlySequence<byte>(bytes)