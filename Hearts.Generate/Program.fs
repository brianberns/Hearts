namespace Hearts.Generate

open System
open System.IO
open System.Runtime
open System.Text

open Hearts.Model
open Hearts.Learn
open Performance

module Program =

    /// Parses command line arguments.
    let private parse (argv : _[]) =
        match argv.Length with
            | 0 -> true, None, 0   // assume game-level payoff by default
            | 1 ->
                match argv[0] with
                    | "Game" -> true, None, 0
                    | "Deal" -> false, None, 0
                    | modelPath ->
                        let chunks =
                            Path.GetFileNameWithoutExtension(modelPath)   // e.g. "AdvantageModel-Game-i001.pt"
                                .Split('-')
                        let isGameLevel =
                            match chunks[1] with
                                | "Game" -> true
                                | "Deal" -> false
                                | _ -> failwith "Invalid payoff level"
                        let iter =
                            Int32.Parse(chunks[2][1 ..])
                        isGameLevel, Some modelPath, iter
            | _ -> failwith $"Invalid arguments: {argv}"

    /// Generates samples for the next iteration.
    [<EntryPoint>]
    let main argv =

        Console.OutputEncoding <- Encoding.UTF8
        PowerThrottling.disable()
        Thread.preventOpenMPThreadExplosion ()

            // parse command line
        let isGameLevel, advModelPathOpt, iter = parse argv

            // get settings
        let settings =
            let writer = TensorBoard.createWriter ()
            Settings.create isGameLevel writer
        Settings.write settings
        if settings.Verbose then
            printfn "Settings:"
            printfn $"   Server garbage collection: {GCSettings.IsServerGC}"
            printfn $"   Iteration: {iter}"
            printfn $"   # deals to generate: {settings.NumDealsPerIteration}"
            printfn $"   Deal batch size: {settings.DealBatchSize}"
            printfn $"   Inference batch size: {settings.InferenceBatchSize}"
            printfn $"   Sample branch rate: {settings.SampleBranchRate}"
            printfn $"   Game level payoff: {settings.GameLevelPayoff}"
            printfn $"   Hidden size: {settings.HiddenSize}"
            printfn $"   # hidden layers: {settings.NumHiddenLayers}"
            printfn $"   Device: {settings.Device}"
            printfn $"   Model directory: {settings.ModelDirPath}"
            printfn $"   Model input size: {Model.inputSize}"
            printfn $"   Model output size: {Model.outputSize}"

            // generate samples
        Generate.generate settings advModelPathOpt (iter + 1)

        0
