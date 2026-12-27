namespace Farse

open System
open System.Text.Json

/// <summary>Represents an error when a <c>Parser</c> fails.</summary>
[<NoComparison; NoEquality>]
type ParseError = {
    /// <summary>Path where the error occurred.</summary>
    Path: JsonPath
    /// <summary>Index in the innermost array.</summary>
    Index: int option
    /// <summary>Parsing or validation error details.</summary>
    Details: string
    /// <summary>Raw JSON value or the parsed value.</summary>
    /// <remarks>Excludes arrays and objects.</remarks>
    Value: string option
    /// <summary>Type that was being parsed.</summary>
    Type: Type
    /// <summary>Exception, if one occurred.</summary>
    Exn: exn option
    /// <summary>Contexts the error passed through.</summary>
    Contexts: string list
}

module ParseError =

    // Functions for appending the path.

    let private append path x =
        { x with Path = JsonPath.append path x.Path }

    let internal withProp name x =
        append (JsonPath.prop name) x

    let internal withIndex n x =
        let index = x.Index |> Option.orElse (Some n)
        { append (JsonPath.index n) x with Index = index }

    let internal withPath path x =
        append path x

    let internal withContext name x =
        { x with Contexts = name :: x.Contexts }

    // Errors

    let internal required path type' =
        {
            Path = path
            Index = None
            Details = "Missing required property."
            Value = None
            Type = type'
            Exn = None
            Contexts = []
        }

    let internal invalid value details type' =
        {
            Path = JsonPath.empty
            Index = None
            Details = details
            Value = Some value
            Type = type'
            Exn = None
            Contexts = []
        }

    let internal details details type' element =
        {
            Path = JsonPath.empty
            Index = None
            Details = details
            Value = JsonElement.tryGetValue element
            Type = type'
            Exn = None
            Contexts = []
        }

    let internal exn (exn:exn) type' element =
        {
            Path = JsonPath.empty
            Index = None
            Details = exn.Message
            Value = JsonElement.tryGetValue element
            Type = type'
            Exn = Some exn
            Contexts = []
        }

    let internal expected expected path type' (element:JsonElement) =
        {
            Path = path
            Index = None
            Details = $"Expected %s{ExpectedKind.asString expected}, but got %s{Kind.asString element.ValueKind}."
            Value = JsonElement.tryGetValue element
            Type = type'
            Exn = None
            Contexts = []
        }

    let internal prop name details type' element =
        {
            Path = JsonPath.prop name
            Index = None
            Details = details
            Value = JsonElement.tryGetValue element
            Type = type'
            Exn = None
            Contexts = []
        }

    let internal index n type' =
        {
            Path = JsonPath.index n
            Index = Some n
            Details = "Index was out of range."
            Value = None
            Type = type'
            Exn = None
            Contexts = []
        }

    /// <summary>Converts a <c>ParseError</c> to a formatted <c>string</c>.</summary>
    /// <example><code>let string = ParseError.asString error</code></example>
    /// <returns>
    /// <code>
    ///     at $.prop[1].prop2
    ///      | In Context.
    ///      | Tried parsing 'Type.
    ///      | Error details.
    ///      = "value"
    /// </code>
    /// </returns>
    let asString error =
        multiline {
            $"at %s{JsonPath.asString error.Path}"

            if not error.Contexts.IsEmpty then
                let context = error.Contexts |> String.concat " > "
                $" | In %s{context}."

            $" | Tried parsing '%s{Type.getName error.Type}."

            if !String.IsNullOrWhiteSpace error.Details then
                $" | %s{error.Details}"

            error.Value
            |> Option.map (sprintf " = %s")
        }

/// <summary>Represents the result of a failed <c>Parser</c>.</summary>
[<NoComparison; NoEquality; RequireQualifiedAccess>]
type ParserError =
    /// <summary>The JSON document could not be parsed.</summary>
    | Json of exn
    /// <summary>A list of <c>ParseError</c> that occurred.</summary>
    | Errors of ParseError list

module ParserError =

    /// <summary>Converts a <c>ParserError</c> to a formatted <c>string</c>.</summary>
    /// <example><code>let string = ParserError.asString error</code></example>
    /// <returns>
    /// <code>
    ///     Parser yielded 1 error[s].
    /// &#160;
    ///     Error[0]:
    ///       at $.prop[1].prop2
    ///        | In Context.
    ///        | Tried parsing 'Type.
    ///        | Error details.
    ///        = "value"
    /// </code>
    /// </returns>
    let asString error =
        match error with
        | ParserError.Json exn -> $"Could not parse JSON: %s{exn.Message}"
        | ParserError.Errors list ->
            let errors =
                list
                |> List.mapi (fun i error ->
                    let msg =
                        error
                        |> ParseError.asString
                        |> String.indent 2

                    $"Error[%i{i}]:\n%s{msg}"
                )
                |> String.concat "\n\n"
                |> String.indent 2

            $"Parser yielded %i{list.Length} error[s].\n\n%s{errors}"