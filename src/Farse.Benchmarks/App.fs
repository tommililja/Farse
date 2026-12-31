open BenchmarkDotNet.Configs
open BenchmarkDotNet.Reports
open BenchmarkDotNet.Running
open Farse.Benchmarks

[<EntryPoint>]
let main args =
    let config =
        ManualConfig
            .Create(DefaultConfig.Instance)
            .WithSummaryStyle(SummaryStyle.Default)
            .HideColumns("Error", "StdDev", "RatioSD")

    let _summary =
        BenchmarkRunner
            .Run<ParserBenchmarks>(config, args)

    0