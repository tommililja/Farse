namespace Farse

module Operators =

    /// <summary>Parses a required property.</summary>
    /// <remarks>
    ///     Property names are matched with ordinal, case-sensitive comparison.
    ///     The last occurrence is chosen when duplicate properties exist.
    ///     Use <c>Prop.key</c> for property names that contain periods or that come from a value.
    /// </remarks>
    /// <exception cref="System.ArgumentNullException">Thrown when the path is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when a path with periods has an empty segment.</exception>
    /// <example><code>let! int = "prop.prop2" &amp;= Parse.int</code></example>
    let inline (&=) path parser =
        Prop.get path parser

    /// <summary>Parses an optional property.</summary>
    /// <remarks>
    ///     Property names are matched with ordinal, case-sensitive comparison.
    ///     The last occurrence is chosen when duplicate properties exist.
    ///     Use <c>Prop.key</c> for property names that contain periods or that come from a value.
    /// </remarks>
    /// <exception cref="System.ArgumentNullException">Thrown when the path is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when a path with periods has an empty segment.</exception>
    /// <example><code>let! int = "prop.prop2" ?= Parse.int</code></example>
    let inline (?=) path parser =
        Prop.tryGet path parser

    /// <summary>Parses an optional property, distinguishing between a missing property and a null value.</summary>
    /// <remarks>
    ///     Property names are matched with ordinal, case-sensitive comparison.
    ///     The last occurrence is chosen when duplicate properties exist.
    ///     Use <c>Prop.key</c> for property names that contain periods or that come from a value.
    /// </remarks>
    /// <exception cref="System.ArgumentNullException">Thrown when the path is null.</exception>
    /// <exception cref="System.ArgumentException">Thrown when a path with periods has an empty segment.</exception>
    /// <example><code>let! int = "prop.prop2" ??= Parse.int</code></example>
    let inline (??=) path parser =
        Prop.tryGet2 path parser