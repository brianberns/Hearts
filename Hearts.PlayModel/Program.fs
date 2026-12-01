namespace Hearts.PlayModel

open System
open System.Diagnostics
open System.IO
open System.Runtime
open System.Text
open System.Threading

open Microsoft.Extensions.FileSystemGlobbing

open TorchSharp

open Hearts
open Hearts.Heuristic
open Hearts.Learn
open Hearts.Model
open Hearts.Train

module Program =

    let parse (argv : _[]) =
        if argv.Length = 0 then
            seq { "AdvantageModel.pt" }
        else
            let matcher = Matcher()
            for arg in argv do
                matcher.AddInclude(arg) |> ignore
            matcher.GetResultsInFullPath(".")

    let run paths =

        let settings =
            let writer = TensorBoard.createWriter ()
            Settings.create writer
        Settings.write settings

        printfn $"Server garbage collection: {GCSettings.IsServerGC}"

        let numGames = 20_000

            // prevent thread explosion
        torch.set_num_threads 1
        ThreadPool.SetMaxThreads(
            Environment.ProcessorCount,
            Environment.ProcessorCount) |> ignore

        for path in paths do
            let stopwatch = Stopwatch.StartNew()
            use model =
                AdvantageModel.load
                    settings.HiddenSize
                    settings.NumHiddenLayers
                    TorchSharp.torch.CPU   // always run on CPU
                    path
            let winRate =
                Tournament.runSeeded
                    0
                    numGames
                    (fun _ -> Killer.player)
                    (Strategy.createPlayerSeeded model)
            printfn $"{Path.GetFileName(path)}: {winRate} ({stopwatch.Elapsed} elapsed, {Process.GetCurrentProcess().Threads.Count} threads)"

    [<EntryPoint>]
    let main argv =
        Console.OutputEncoding <- Encoding.UTF8
        parse argv |> run
        0
