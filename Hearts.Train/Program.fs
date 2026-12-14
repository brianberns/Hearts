namespace Hearts.Train

open System
open System.IO
open System.Runtime
open System.Text

open Hearts.Learn
open Hearts.Model
open Performance

module Program =

    /// Parses command line arguments.
    let parse (argv : _[]) =

            // get file paths
        let paths =
            [|
                for arg in argv do
                    let full = Path.GetFullPath(arg)
                    yield! Directory.GetFiles(
                        Path.GetDirectoryName(full),
                        Path.GetFileName(full))
            |]

            // determine payoff level
        let isGameLevelPayoff =
            paths
                |> Seq.map (fun (path : string) ->
                    let chunks = Path.GetFileName(path).Split('-')
                    chunks.Length >= 2 && chunks[1] = "Game")   // e.g. "AdvantageSamples-Game-i001-15916.bin"
                |> Seq.distinct
                |> Seq.exactlyOne

        paths, isGameLevelPayoff

    /// Runs training.
    let run settings paths =

            // get training data
        let sampleStores =
            Array.map AdvantageSampleStore.openRead paths

        if sampleStores.Length > 0 then

                // log input
            if settings.Verbose then
                printfn "Sample stores:"
                for store in sampleStores do
                    printfn $"   {Path.GetFileName(store.Path)}: {store.Count} samples"

                // train model
            use model =
                new AdvantageModel(
                    settings.GameLevelPayoff,
                    settings.HiddenSize,
                    settings.NumHiddenLayers,
                    settings.DropoutRate,
                    settings.Device)
            let group = { Stores = sampleStores }
            Trainer.train settings group model

        elif settings.Verbose then
            printfn "No sample stores found"

    /// Generates samples for the next iteration.
    [<EntryPoint>]
    let main argv =

        Console.OutputEncoding <- Encoding.UTF8
        PowerThrottling.disable ()
        Thread.preventOpenMPThreadExplosion ()

            // parse command line
        let paths, isGameLevel = parse argv

            // get settings
        let settings =
            let writer = TensorBoard.createWriter ()
            Settings.create isGameLevel writer
        Settings.write settings
        if settings.Verbose then
            printfn "Settings:"
            printfn $"   Server garbage collection: {GCSettings.IsServerGC}"
            printfn $"   Game level payoff: {settings.GameLevelPayoff}"
            printfn $"   Hidden size: {settings.HiddenSize}"
            printfn $"   # hidden layers: {settings.NumHiddenLayers}"
            printfn $"   # training epochs: {settings.NumTrainingEpochs}"
            printfn $"   Training batch size: {settings.TrainingBatchSize}"
            printfn $"   Training sub-batch size: {settings.TrainingSubBatchSize}"
            printfn $"   Dropout rate: {settings.DropoutRate}"
            printfn $"   Learning rate: {settings.LearningRate}"
            printfn $"   # evaluation games: {settings.NumEvaluationGames}"
            printfn $"   Device: {settings.Device}"
            printfn $"   Model directory: {settings.ModelDirPath}"
            printfn $"   Model input size: {Model.inputSize}"
            printfn $"   Model output size: {Model.outputSize}"

            // run training
        run settings paths

        0
