namespace Farse

open System
open System.Text.Encodings.Web
open System.Text.Json

[<AutoOpen>]
module internal Common =

    [<AutoOpen>]
    module Operators =

        let inline private nullArg name (msg:string) =
            ArgumentNullException(name, msg) |> raise

        let inline notNull (name:string) (msg:string) (x:'a | null) =
            if isNull x then nullArg name msg

        let inline notWhitespace (name:string) (msg:string) (x:string) =
            if String.forall Char.IsWhiteSpace x then invalidArg name msg

        let inline notEmpty name msg list =
            if List.isEmpty list then invalidArg name msg

        let inline (!) x y = x y |> not

    module JsonDocumentOptions =

        let Default =
            JsonDocumentOptions (
                AllowTrailingCommas = true,
                CommentHandling = JsonCommentHandling.Skip
            )

    module JsonWriterOptions =

        let indented =
            JsonWriterOptions (
                Indented = true,
                IndentSize = 4,
                NewLine = "\n",
                Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping,
                SkipValidation = true
            )

        let raw =
            JsonWriterOptions (
                Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping,
                SkipValidation = true
            )

    type JsonElement with

        member inline this.isNull =
            this.ValueKind = Kind.Null

        member inline this.isUndefined =
            this.ValueKind = Kind.Undefined

        member inline this.isNullOrUndefined =
            this.ValueKind = Kind.Null || this.ValueKind = Kind.Undefined

        member inline this.isString =
            this.ValueKind = Kind.String

        member inline this.isObject =
            this.ValueKind = Kind.Object

    module JsonElement =

        let inline tryGetValue (e:JsonElement) =
            match e.ValueKind with
            | Kind.Undefined | Kind.Object | Kind.Array -> None
            | Kind.Null -> Some "null"
            | _ -> Some <| e.GetRawText()

        // Undefined elements are not clonable.
        let inline clone (e:JsonElement) =
            match e.ValueKind with
            | Kind.Undefined -> JsonElement() // Undefined.
            | _ -> e.Clone()

    module Key =

        [<Literal>]
        let private Null = '\u0000'

        let replace (name:string) =
            name.Replace('.', Null)

        let restore (name:string) =
            name.Replace(Null, '.')

    module String =

        let inline isNull (string:string | null) =
            isNull string

        let inline indent n (string:string) =
            string.Split('\n')
            |> Array.map (fun line -> String.replicate n " " + line)
            |> String.concat "\n"

    module Type =

        let private fromType = function
            | "Int16" -> "int16"
            | "Int32" -> "int"
            | "Int64" -> "int64"
            | "Int128" -> "int128"
            | "Byte" -> "byte"
            | "SByte" -> "sbyte"
            | "UInt16" -> "uint16"
            | "UInt32" -> "uint"
            | "UInt64" -> "uint64"
            | "UInt128" -> "uint128"
            | "Double" -> "float"
            | "Single" -> "float32"
            | "Boolean" -> "bool"
            | "String" -> "string"
            | "Char" -> "char"
            | "Decimal" -> "decimal"
            | "BigInteger" -> "bigint"
            | "Object" -> "obj"
            | name -> name

        let private fromGenericType (args:string array) name =
            let first = args[0]
            let joined = String.concat ", " args

            match name with
            | "FSharpOption" -> $"%s{first} option"
            | "FSharpValueOption" -> $"%s{first} voption"
            | "FSharpList" -> $"%s{first} list"
            | "FSharpSet" -> $"%s{first} Set"
            | "FSharpMap" -> $"Map<%s{joined}>"
            | "FSharpResult" -> $"Result<%s{joined}>"
            | "IEnumerable" -> $"%s{first} seq"
            | "Tuple" -> $"""(%s{String.concat " * " args})"""
            | "ValueTuple" -> $"""struct (%s{String.concat " * " args})"""
            | _ -> $"%s{name}<%s{joined}>"

        let rec getName = function
            | x when x = typeof<unit> -> "unit"
            | x when x.IsArray -> $"%s{getName (x.GetElementType() |> nonNull)} array"
            | x when x.IsGenericType && x.Name.IndexOf('`') >= 0 ->
                let name = x.Name.Substring(0, x.Name.IndexOf('`'))
                let args =
                    x.GetGenericArguments()
                    |> Array.map getName

                fromGenericType args name
            | x -> fromType x.Name

        // Currently only used for numbers.
        let inline articleOf<'a> =
            match typeof<'a>.Name with
            | "Int16" | "Int32" | "Int64" | "Int128" | "SByte" -> "an"
            | _ -> "a"

    module Error =

        let inline toList x =
            match x with
            | Ok _ -> []
            | Error x -> x

        let inline list x =
            List.singleton x
            |> Error