namespace Hearts.Experiments

open System
open System.Diagnostics
open System.IO
open System.Threading.Tasks

open TorchSharp
open type torch
open FSharp.Core.Operators   // reclaim "float32" and other F# operators

open Hearts.Learn
open Hearts.Model

/// A repeatable training run, for finding what limits training: Hearts.Train's loss, weights, batches and
/// read-ahead, but with fixed seeds, the same holdout for every run on the same stores, a fixed number of
/// epochs, and settings that can be changed from the command line. After the last epoch, the model duels
/// production. Besides the holdout loss, each epoch reports the loss with dropout off on a fixed sample of
/// the training data: if it is no lower than the holdout's, the network is underfitting (capacity,
/// optimization or dropout limits it); if it is well below, it is overfitting (more data would help).
module TrainRun =

    /// What a run can vary. The defaults are Hearts.Train's.
    type Config =
        {
            /// Number of stores to use from each iteration.
            Data : (int * int)[]

            /// Most samples to train on, chosen at random from those stores.
            MaxSamples : int

            Epochs : int
            BatchSize : int
            LearningRate : float

            /// Lower the learning rate along a half cosine, to zero at the end of the run?
            CosineDecay : bool

            Dropout : float
            HiddenSize : int
            HiddenLayers : int

            /// How to scale the regrets in stores from before Hearts.Generate did so: its AbsolutePayoffScale
            /// and RelativePayoffScale. Newer stores are used as they are.
            Scale : float
            Rescale : float

            DuelGames : int
        }

    /// Half of the stores of iteration 5's take 3, for 8 epochs.
    let defaultConfig =
        {
            Data = [| 2, 5; 3, 6; 4, 6; 5, 6 |]
            MaxSamples = Int32.MaxValue
            Epochs = 8
            BatchSize = 500_000
            LearningRate = 1e-3
            CosineDecay = false
            Dropout = 0.1
            HiddenSize = AdvantageModel.standardHiddenSize
            HiddenLayers = 4
            Scale = 100.0
            Rescale = 1.0
            DuelGames = 40_000
        }

    /// Applies a "key=value" argument to the given configuration.
    let private configure config (arg : string) =
        match arg.Split('=') with
            | [| "data"; value |] ->
                let data =
                    value.Split(',')
                        |> Array.map (fun part ->
                            match part.Split(':') with
                                | [| iteration; count |] -> int iteration, int count
                                | _ -> failwith $"expected iteration:count, not {part}")
                { config with Data = data }
            | [| "samples"; value |] -> { config with MaxSamples = int value }
            | [| "epochs"; value |] -> { config with Epochs = int value }
            | [| "batch"; value |] -> { config with BatchSize = int value }
            | [| "lr"; value |] -> { config with LearningRate = float value }
            | [| "decay"; "none" |] -> { config with CosineDecay = false }
            | [| "decay"; "cosine" |] -> { config with CosineDecay = true }
            | [| "dropout"; value |] -> { config with Dropout = float value }
            | [| "hidden"; value |] -> { config with HiddenSize = int value }
            | [| "layers"; value |] -> { config with HiddenLayers = int value }
            | [| "scale"; value |] -> { config with Scale = float value }
            | [| "rescale"; value |] -> { config with Rescale = float value }
            | [| "games"; value |] -> { config with DuelGames = int value }
            | _ -> failwith $"unknown setting: {arg}"

    /// Largest number of samples on the GPU at once, and the sizes of the holdout and of the training
    /// samples that are evaluated with dropout off.
    let private subBatchSize = 50_000
    let private maxHoldout = 1_000_000
    let private maxFitCheck = 500_000

    /// Samples in memory, packed as the stores hold them.
    type private SubBatch =
        {
            Encodings : byte[]
            Regrets : float32[]
            Weights : float32[]
        }
        member this.Length = this.Weights.Length

    let private read config (areScaled : bool[]) (stores : AdvantageSampleStore[]) (pairs : struct (int16 * int)[]) =
        let subBatch =
            {
                Encodings = Array.zeroCreate (pairs.Length * Encoding.packedSize)
                Regrets = Array.zeroCreate (pairs.Length * Model.outputSize)
                Weights = Array.zeroCreate pairs.Length
            }
        pairs
            |> Array.Parallel.iteri (fun iRow (struct (iStore, iSample)) ->
                let store = stores[int iStore]
                AdvantageSampleStore.readPacked (int64 iSample) subBatch.Encodings subBatch.Regrets iRow store
                if not areScaled[int iStore] then
                    PayoffScale.scaleRow
                        (float32 config.Scale) config.Rescale subBatch.Encodings subBatch.Regrets iRow
                subBatch.Weights[iRow] <- sqrt (float32 store.Iteration))   // squared by the MSE
        subBatch

    /// Applies the given function to each item in the background, starting each item when the one before it
    /// is requested.
    let private startAhead (f : 'a -> 'b) items =
        seq {
            for item in items do
                Some (Task.Run<'b>(fun () -> f item))
            None   // so the last task has a successor
        }
            |> Seq.pairwise
            |> Seq.choose fst

    /// Hearts.Train's loss for the given samples. Every temporary is named, so that none is finalized while
    /// native code uses it (https://github.com/dotnet/TorchSharp/issues/1583).
    let private getLoss (model : AdvantageModel) (samples : SubBatch) =
        let n = int64 samples.Length
        use packed =
            torch.tensor(
                samples.Encodings, ReadOnlySpan [| n; int64 Encoding.packedSize |], device = model.Device)
        use inputs = Encoding.unpackMany packed
        use targets =
            torch.tensor(samples.Regrets, ReadOnlySpan [| n; int64 Model.outputSize |], device = model.Device)
        use weights = torch.tensor(samples.Weights, ReadOnlySpan [| n; 1L |], device = model.Device)
        use outputs = model.forward(inputs)
        use outputs' = weights * outputs
        use targets' = weights * targets
        torch.nn.functional.mse_loss(outputs', targets')

    /// Mean of the given (value, weight) pairs.
    let private weightedMean pairs =
        let total = pairs |> Seq.sumBy (fun (value, weight : int) -> value * float weight)
        total / float (pairs |> Seq.sumBy snd)

    /// Loss on samples grouped by iteration, with dropout off: overall, and for each iteration without its
    /// weight.
    let private evaluate (model : AdvantageModel) (groups : (int * SubBatch[])[]) =
        model.eval()
        use _ = torch.no_grad()
        let byIteration =
            groups
                |> Array.map (fun (iteration, subBatches) ->
                    let loss =
                        subBatches
                            |> Array.map (fun subBatch ->
                                use loss = getLoss model subBatch
                                float (loss.item<float32>()), subBatch.Length)
                            |> weightedMean
                    iteration, loss, subBatches |> Array.sumBy _.Length)
        model.train()
        let overall = byIteration |> Seq.map (fun (_, loss, n) -> loss, n) |> weightedMean
        overall, byIteration |> Array.map (fun (iteration, loss, _) -> iteration, loss / float iteration)

    /// Trains on one batch, accumulating gradients over its sub-batches, and answers its mean loss.
    let private trainBatch model batchSize (optimizer : torch.optim.Optimizer) (batch : SubBatch[]) =
        optimizer.zero_grad()
        let loss =
            batch
                |> Array.map (fun samples ->
                    use rawLoss = getLoss model samples
                    use scale = (float32 samples.Length / float32 batchSize).ToScalar()
                    use scaledLoss = rawLoss.mul(scale)
                    scaledLoss.backward()
                    float (rawLoss.item<float32>()), samples.Length)
                |> weightedMean
        use _ = optimizer.step()
        loss

    /// Opens the configured number of stores from each iteration's folder, in order of name.
    let private openStores storeRoot config =
        [|
            for iteration, count in config.Data do
                let paths =
                    Directory.GetFiles(
                        Path.Combine(storeRoot, $"Iter%03d{iteration}"),
                        $"AdvantageSamples-Game-i%03d{iteration}-*.bin")
                        |> Array.sort
                if paths.Length < count then
                    failwith $"iteration {iteration} has only {paths.Length} stores"
                for path in Array.take count paths do
                    AdvantageSampleStore.openRead path
        |]

    /// Every sample in the given stores.
    let private indexSamples (stores : AdvantageSampleStore[]) =
        let starts = stores |> Array.scan (fun start store -> start + int store.Count) 0
        let pairs = Array.zeroCreate<struct (int16 * int)> (Array.last starts)
        for iStore = 0 to stores.Length - 1 do
            for iSample = 0 to starts[iStore + 1] - starts[iStore] - 1 do
                pairs[starts[iStore] + iSample] <- struct (int16 iStore, iSample)
        pairs

    /// Trains a model with the given seed, writing its checkpoints and a table of its epochs to a new folder,
    /// then duels its last checkpoint against the champion.
    let run storeRoot (championPath : string) (outputDir : string) (seed : int) args =

        let config = Array.fold configure defaultConfig args
        if config.BatchSize % min subBatchSize config.BatchSize <> 0 then
            failwith $"the batch size must be a multiple of {subBatchSize}"
        if not (File.Exists championPath) then failwith $"{championPath} not found"
        if Directory.Exists outputDir then failwith $"{outputDir} already exists"
        Directory.CreateDirectory outputDir |> ignore
        printfn $"seed {seed}, %A{config}"

            // index the samples, setting aside the same ones whatever the seed
        let stores = openStores storeRoot config
        let areScaled = stores |> Array.map PayoffScale.isScaled
        let nScaled = areScaled |> Array.where id |> Array.length
        printfn $"{nScaled} stores already scaled, {stores.Length - nScaled} to scale here"
        if nScaled > 0 && (config.Scale <> defaultConfig.Scale || config.Rescale <> defaultConfig.Rescale) then
            failwith "scale and rescale can't be changed for stores that are already scaled"
        let read = read config areScaled stores
        let pairs = indexSamples stores
        Random(20261223).Shuffle(pairs.AsSpan())
        let nHoldout = min maxHoldout (pairs.Length / 100)
        let nTrain = min config.MaxSamples (pairs.Length - nHoldout)
        let training = ArraySegment(pairs, nHoldout, nTrain)
        let readGroups (pairs : struct (int16 * int)[]) =
            pairs
                |> Array.groupBy (fun (struct (iStore, _)) -> stores[int iStore].Iteration)
                |> Array.sortBy fst
                |> Array.map (fun (iteration, pairs) ->
                    iteration, pairs |> Array.chunkBySize subBatchSize |> Array.map read)
        let holdout = readGroups pairs[.. nHoldout - 1]
        let fitCheck = readGroups (training.Slice(0, min maxFitCheck nTrain).ToArray())
        let batchesPerEpoch = (nTrain + config.BatchSize - 1) / config.BatchSize
        let nSteps = config.Epochs * batchesPerEpoch
        printfn $"{stores.Length} stores, {nTrain:N0} training samples, {nHoldout:N0} held out, {batchesPerEpoch:N0} batches an epoch"

            // everything random from here on follows the seed
        torch.manual_seed(int64 seed) |> ignore
        let rng = Random(seed)
        use model =
            new AdvantageModel(true, config.HiddenSize, config.HiddenLayers, config.Dropout, torch.CUDA)
        torch.cuda.manual_seed_all(int64 seed)   // for dropout: the seed above doesn't reach the GPU's generator
        use optimizer = torch.optim.Adam(model.parameters(), config.LearningRate)
        model.train()
        printfn $"{model.parameters() |> Seq.sumBy _.numel():N0} parameters"

        let iterations = holdout |> Array.map fst
        let csvPath = Path.Combine(outputDir, "epochs.csv")
        let byIterationHeader = iterations |> Array.map (sprintf "holdout i%03d") |> String.concat ","
        File.WriteAllText(csvPath, $"epoch,training loss,fit loss,holdout loss,{byIterationHeader},seconds,seconds per batch,seconds waiting\n")
        printfn "%5s %10s %10s %10s %s %9s %8s %8s" "epoch" "training" "fit" "holdout"
            (iterations |> Array.map (sprintf "%9s" << sprintf "i%03d") |> String.concat " ") "minutes" "s/batch" "waiting"

        let getCheckpointPath epoch =
            Path.Combine(outputDir, $"AdvantageModel-Game-{DirectoryInfo(outputDir).Name}-e%03d{epoch}.pt")

        for epoch in 1 .. config.Epochs do
            rng.Shuffle(training.AsSpan())
            let watch = Stopwatch.StartNew()
            let waiting = Stopwatch()
            let subBatchSize = min subBatchSize config.BatchSize
            let batches =
                training
                    |> Seq.chunkBySize subBatchSize
                    |> Seq.chunkBySize (config.BatchSize / subBatchSize)
                    |> startAhead (Array.map read)
            let trainingLoss =
                [|
                    for iBatch, task in Seq.indexed batches do
                        if config.CosineDecay then
                            let progress = float ((epoch - 1) * batchesPerEpoch + iBatch) / float nSteps
                            let rate = config.LearningRate * 0.5 * (1.0 + cos (Math.PI * progress))
                            for group in optimizer.ParamGroups do group.LearningRate <- rate
                        waiting.Start()
                        let batch = task.Result
                        waiting.Stop()
                        trainBatch model config.BatchSize optimizer batch, batch |> Array.sumBy _.Length
                |] |> weightedMean
            let seconds = watch.Elapsed.TotalSeconds

            let fitLoss, _ = evaluate model fitCheck
            let holdoutLoss, byIteration = evaluate model holdout
            model.save(getCheckpointPath epoch) |> ignore

            let perBatch = seconds / float batchesPerEpoch
            let columns = byIteration |> Array.map (fun (_, loss) -> $"%.6f{loss}") |> String.concat ","
            File.AppendAllText(csvPath, $"{epoch},%.6f{trainingLoss},%.6f{fitLoss},%.6f{holdoutLoss},{columns},%.1f{seconds},%.3f{perBatch},%.1f{waiting.Elapsed.TotalSeconds}\n")
            printfn "%5d %10.5f %10.5f %10.5f %s %9.1f %8.2f %7.0f%%" epoch trainingLoss fitLoss holdoutLoss
                (byIteration |> Array.map (fun (_, loss) -> sprintf "%9.5f" loss) |> String.concat " ")
                (seconds / 60.0) perBatch (100.0 * waiting.Elapsed.TotalSeconds / seconds)

        for store in stores do store.Dispose()
        if config.DuelGames > 0 then
            Duel.run (getCheckpointPath config.Epochs) championPath 20261206 config.DuelGames
