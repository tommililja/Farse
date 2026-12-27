namespace Farse

open System
open System.Text.Json

module Prop =

    let inline private createPath (array:string array) =
        array
        |> Array.map JsonPath.segment
        |> String.concat String.Empty
        |> JsonPath

    let inline private select path count =
        path
        |> Array.take count
        |> createPath

    let inline private fold path element =
        path
        |> Array.fold (fun struct (element:JsonElement, count) (name:string) ->
            match element.ValueKind with
            | Kind.Object -> struct (element.TryGetProperty(name) |> snd, count + 1)
            | _ -> struct (element, count)
        ) (struct (element, 0))

    let private parse (name:string) (Parser parse) : Parser<'r> =
        Parser (fun element ->
            match element.ValueKind with
            | Kind.Object ->
                match element.TryGetProperty(name) with
                | true, prop ->
                    match parse prop with
                    | Ok x -> Ok x
                    | Error errors ->
                        errors
                        |> List.map (ParseError.withProp name)
                        |> Error
                | _ ->
                    typeof<'r>
                    |> ParseError.required (JsonPath.prop name)
                    |> Error.list
            | _ ->
                element
                |> ParseError.expected ExpectedKind.Object JsonPath.empty typeof<'r>
                |> Error.list
        )

    let private tryParse (name:string) (Parser parse) : Parser<'r option> =
        Parser (fun element ->
            match element.ValueKind with
            | Kind.Object ->
                match element.TryGetProperty(name) with
                | true, prop when not prop.isNull ->
                    match parse prop with
                    | Ok x -> Ok <| Some x
                    | Error errors ->
                        errors
                        |> List.map (ParseError.withProp name)
                        |> Error
                | _ -> Ok None
            | _ ->
                element
                |> ParseError.expected ExpectedKind.Object JsonPath.empty typeof<'r>
                |> Error.list
        )

    let private tryParse2 (name:string) (Parser parse) : Parser<'r option option> =
        Parser (fun element ->
            match element.ValueKind with
            | Kind.Object ->
                match element.TryGetProperty(name) with
                | true, prop when prop.isNull -> Ok <| Some None
                | true, prop ->
                    match parse prop with
                    | Ok x -> Ok <| Some (Some x)
                    | Error errors ->
                        errors
                        |> List.map (ParseError.withProp name)
                        |> Error
                | _ -> Ok None
            | _ ->
                element
                |> ParseError.expected ExpectedKind.Object JsonPath.empty typeof<'r>
                |> Error.list
        )

    let private traverse path (Parser parse) : Parser<'r> =
        Parser (fun root ->
            match fold path root with
            | element, count when element.isUndefined ->
                typeof<'r>
                |> ParseError.required (select path count)
                |> Error.list
            | element, count when count = path.Length ->
                match parse element with
                | Ok x -> Ok x
                | Error errors ->
                    errors
                    |> List.map (
                        createPath path
                        |> ParseError.withPath
                    )
                    |> Error
            | element, count ->
                element
                |> ParseError.expected ExpectedKind.Object (select path count) typeof<'r>
                |> Error.list
        )

    let private tryTraverse path (Parser parse) : Parser<'r option> =
        Parser (fun element ->
            match fold path element with
            | element, count when count > 0 && element.isNullOrUndefined -> Ok None
            | element, count when count = path.Length ->
                match parse element with
                | Ok x -> Ok <| Some x
                | Error errors ->
                    errors
                    |> List.map (
                        createPath path
                        |> ParseError.withPath
                    )
                    |> Error
            | element, count ->
                element
                |> ParseError.expected ExpectedKind.Object (select path count) typeof<'r>
                |> Error.list
        )

    let private tryTraverse2 path (Parser parse) : Parser<'r option option> =
        Parser (fun element ->
            match fold path element with
            | element, count when element.isNull && count = path.Length -> Ok <| Some None
            | element, count when count > 0 && element.isNullOrUndefined -> Ok None
            | element, count when count = path.Length ->
                match parse element with
                | Ok x -> Ok <| Some (Some x)
                | Error errors ->
                    errors
                    |> List.map (
                        createPath path
                        |> ParseError.withPath
                    )
                    |> Error
            | element, count ->
                element
                |> ParseError.expected ExpectedKind.Object (select path count) typeof<'r>
                |> Error.list
        )

    /// <summary>Creates a key that is matched as a single property.</summary>
    /// <remarks>Use for property names that contain periods or that come from a value.</remarks>
    /// <exception cref="System.ArgumentNullException">Thrown when the name is null.</exception>
    /// <example><code>let! int = Prop.key "prop.prop2" &amp;= Parse.int</code></example>
    let key (name:string) =
        notNull (nameof name) "Key name was null." name
        Key.replace name

    /// <summary>Parses a required property.</summary>
    /// <remarks>
    ///     Property names are matched with ordinal, case-sensitive comparison.
    ///     The last occurrence is chosen when duplicate properties exist.
    ///     Use <c>Prop.key</c> for property names that contain periods or that come from a value.
    /// </remarks>
    /// <exception cref="System.ArgumentNullException">Thrown when the path is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when a path with periods has an empty segment.</exception>
    /// <example><code>let! int = Prop.get "prop.prop2" Parse.int</code></example>
    let get path parser =
        match path with
        | Prop name -> parse name parser
        | Path path -> traverse path parser

    /// <summary>Parses an optional property.</summary>
    /// <remarks>
    ///     Property names are matched with ordinal, case-sensitive comparison.
    ///     The last occurrence is chosen when duplicate properties exist.
    ///     Use <c>Prop.key</c> for property names that contain periods or that come from a value.
    /// </remarks>
    /// <exception cref="System.ArgumentNullException">Thrown when the path is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when a path with periods has an empty segment.</exception>
    /// <example><code>let! int = Prop.tryGet "prop.prop2" Parse.int</code></example>
    let tryGet path parser =
        match path with
        | Prop name -> tryParse name parser
        | Path path -> tryTraverse path parser

    /// <summary>Parses an optional property, distinguishing between a missing property and a null value.</summary>
    /// <remarks>
    ///     Property names are matched with ordinal, case-sensitive comparison.
    ///     The last occurrence is chosen when duplicate properties exist.
    ///     Use <c>Prop.key</c> for property names that contain periods or that come from a value.
    /// </remarks>
    /// <exception cref="System.ArgumentNullException">Thrown when the path is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when a path with periods has an empty segment.</exception>
    /// <example><code>let! int = Prop.tryGet2 "prop.prop2" Parse.int</code></example>
    let tryGet2 path parser =
        match path with
        | Prop name -> tryParse2 name parser
        | Path path -> tryTraverse2 path parser