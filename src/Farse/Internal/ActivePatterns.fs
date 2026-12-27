namespace Farse

open System
open System.Text.Json

[<AutoOpen>]
module internal ActivePatterns =

    let inline (|IsExpectedKind|_|) (e:JsonElement) = function
        | ExpectedKind.Any -> not e.isUndefined
        | ExpectedKind.Array -> e.ValueKind = Kind.Array
        | ExpectedKind.Bool -> e.ValueKind = Kind.True || e.ValueKind = Kind.False
        | ExpectedKind.Null -> e.ValueKind = Kind.Null
        | ExpectedKind.Number -> e.ValueKind = Kind.Number
        | ExpectedKind.Object -> e.ValueKind = Kind.Object
        | ExpectedKind.String -> e.ValueKind = Kind.String

    let (|Prop|Path|) (path:string) =
        notNull (nameof path) "Path was null." path
        if path.Contains('.')
        then
            match path.Split('.') with
            | [| name |] -> Prop (Key.restore name)
            | segments when Array.exists String.IsNullOrEmpty segments -> invalidArg (nameof path) $"Path '%s{path}' was invalid."
            | segments -> Path (Array.map Key.restore segments)
        else
            Prop (Key.restore path)

    let inline (|Empty|_|) string =
        String.IsNullOrWhiteSpace(string)