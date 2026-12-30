namespace Hearts.Generate

open System
open System.IO
open System.Runtime
open System.Text

open Hearts.Model
open Hearts.Learn
open Performance

module Program =

    /// Parses a model's payoff level and iteration from its file
    /// name, e.g. "AdvantageModel-Game-i001-e010.pt".
    let private parseModel (modelPath : string) =
        let chunks =
            Path.GetFileNameWithoutExtension(modelPath)
                .Split('-')
        let isGameLevel =
            match chunks[1] with
                | "Game" -> true
                | "Deal" -> false
                | _ -> failwith "Invalid payoff level"
        let iter = Int32.Parse(chunks[2][1 ..])
        isGameLevel, iter

    /// Parses an explicit payoff level.
    let private parseLevel = function
        | "Game" -> true
        | "Deal" -> false
        | level -> failwith $"Invalid payoff level: {level}"

    /// Parses command line arguments: an optional payoff level and an
    /// optional model. Answers the payoff level, the model, and the
    /// iteration whose samples are generated next, less one.
    let private parse (argv : _[]) =
        match argv with
            | [||] -> false, None, 0   // assume deal-level payoff by default
            | [| ("Game" | "Deal") as level |] ->
                parseLevel level, None, 0
            | [| modelPath |] ->
                let isGameLevel, iter = parseModel modelPath
                isGameLevel, Some modelPath, iter
            | [| level; modelPath |] ->
                let isGameLevel = parseLevel level
                let isModelGameLevel, iter = parseModel modelPath
                if isGameLevel = isModelGameLevel then
                    isGameLevel, Some modelPath, iter
                elif isGameLevel then
                    true, Some modelPath, 0   // warm start: a deal-level model generates game-level iteration 1
                else failwith "A game-level model can't generate deal-level samples"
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
            printfn $"   Absolute payoff scale: {settings.AbsolutePayoffScale}"
            printfn $"   Relative payoff scale: {settings.RelativePayoffScale}"
            printfn $"   Hidden size: {settings.HiddenSize}"
            printfn $"   # hidden layers: {settings.NumHiddenLayers}"
            printfn $"   Device: {settings.Device}"
            printfn $"   Model directory: {settings.ModelDirPath}"
            printfn $"   Model input size: {Model.inputSize}"
            printfn $"   Model output size: {Model.outputSize}"

            // generate samples
        Generate.generate settings advModelPathOpt (iter + 1)

        0
