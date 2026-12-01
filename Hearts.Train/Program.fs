namespace Hearts.Train

open System
open System.IO
open System.Runtime
open System.Text

open Hearts.Learn
open Hearts.Model

module Program =

    let run () =

            // get settings
        let settings =
            let writer = TensorBoard.createWriter ()
            Settings.create writer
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

            // get training data
        let sampleStores =
            let pattern =
                let level =
                    if settings.GameLevelPayoff then "Game"
                    else "Deal"
                $"AdvantageSamples-{level}-*.bin"
            DirectoryInfo(settings.ModelDirPath)
                .GetFiles(pattern)
                |> Array.map (
                    _.FullName >> AdvantageSampleStore.openRead)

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

    Console.OutputEncoding <- Encoding.UTF8
    Environment.SetEnvironmentVariable("OMP_NUM_THREADS", "1")   // performance optimization to avoid thread explosion
    run ()
