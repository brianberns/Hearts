namespace Hearts.PlayModel

open System
open System.Diagnostics
open System.IO
open System.Runtime
open System.Text

open Hearts.Learn
open Hearts.Model
open Hearts.Train

module Program =

    /// Parses command line arguments.
    let parse (argv : _[]) =
        seq {
            for arg in argv do
                let full = Path.GetFullPath(arg)
                yield! Directory.GetFiles(
                    Path.GetDirectoryName(full),
                    Path.GetFileName(full))
        }

    /// Evaluates each of the given models.
    let run paths =

            // get settings
        let settings =
            let writer = TensorBoard.createWriter ()
            { Settings.create true writer   // payoff level doesn't matter here
                with NumEvaluationGames = 20_000 }
        Settings.write settings
        if settings.Verbose then
            printfn $"Server garbage collection: {GCSettings.IsServerGC}"

            // evaluate models
        for path in paths do
            let stopwatch = Stopwatch.StartNew()

                // load model
            use model =
                AdvantageModel.load
                    settings.HiddenSize
                    settings.NumHiddenLayers
                    TorchSharp.torch.CPU   // always run on CPU
                    path

                // evaluate model
            let winRate =
                let settings =
                    { settings with GameLevelPayoff = model.IsGameLevel }
                Trainer.evaluate settings model

                // log results
            let fileName = Path.GetFileName(path)
            if settings.Verbose then
                printfn $"{fileName}: {winRate} ({stopwatch.Elapsed} elapsed)"
            let chunks = fileName.Split([| '-'; '.' |])   // e.g "AdvantageModel-Deal-i003-e036.pt"
            let payoffLevel = chunks[1]
            let epoch = Int32.Parse(chunks[3][1..])
            settings.Writer.add_scalar(
                $"tournament win rate/{payoffLevel}", winRate, epoch)

    [<EntryPoint>]
    let main argv =
        Console.OutputEncoding <- Encoding.UTF8
        Environment.SetEnvironmentVariable("OMP_NUM_THREADS", "1")   // performance optimization to avoid thread explosion
        parse argv |> run
        0
