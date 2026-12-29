namespace Hearts.Train

open System
open System.IO
open System.Diagnostics
open System.Threading.Tasks

open TorchSharp
open type torch
open type torch.nn
open type torch.optim
open FSharp.Core.Operators   // reclaim "float32" and other F# operators

open Hearts
open Hearts.Heuristic
open Hearts.Learn
open Hearts.Model

module Trainer =

    /// A chunk of training data that fits on the GPU and in
    /// memory, packed as the sample stores hold it, one row per
    /// sample.
    type private SubBatch =
        {
            /// Packed encodings, Encoding.packedSize
            /// bytes per row.
            Encodings : byte[]

            /// Regrets, Model.outputSize per row.
            Regrets : float32[]

            /// Weights, one per row.
            Weights : float32[]
        }

        /// Number of samples in this sub-batch.
        member this.Length = this.Weights.Length

    module private SubBatch =

        /// Reads the given samples into a sub-batch.
        let read
            settings
            (sampleStores : AdvantageSampleStoreGroup)
            (indexPairs : _[]) =
            let n = indexPairs.Length
            let subBatch =
                {
                    Encodings =
                        Array.zeroCreate
                            (n * Encoding.packedSize)
                    Regrets = Array.zeroCreate (n * Model.outputSize)
                    Weights = Array.zeroCreate n
                }
            indexPairs
                |> Array.Parallel.iteri (fun iRow (struct (iStore, iSample)) ->
                    let store = sampleStores[int iStore]
                    AdvantageSampleStore.readPacked (int64 iSample)
                        subBatch.Encodings subBatch.Regrets iRow store
                    if settings.GameLevelPayoff then
                        PayoffScale.rescale
                            subBatch.Encodings subBatch.Regrets iRow
                    subBatch.Weights[iRow] <-
                        sqrt (float32 store.Iteration))   // MSE loss will square this, resulting in linear weight
            subBatch

    /// A logical batch of training data that might be too
    /// large to fit on the GPU.
    type private Batch = SubBatch[]

    /// Indexes every sample in the given stores, optimized for
    /// space.
    let private indexSamples (sampleStores : AdvantageSampleStoreGroup) =
        assert(sampleStores.Count <= int Int16.MaxValue)
        assert(sampleStores.NumSamples <= int64 Array.MaxLength)

            // get the overall index of the first sample in each store
        let starts =
            Array.init sampleStores.Count (fun i ->
                int sampleStores[i].Count)
                |> Array.scan (+) 0

            // create an index for each sample
        let indexPairs = Array.zeroCreate (int sampleStores.NumSamples)
        for iStore = 0 to sampleStores.Count - 1 do
            let start = starts[iStore]
            for iSample = 0 to int sampleStores[iStore].Count - 1 do
                indexPairs[start + iSample]
                    <- struct (int16 iStore, iSample)
        indexPairs

    /// Applies the given function to each item in the background,
    /// starting each item when the one before it is requested.
    let private startAhead (f : 'a -> 'b) items =
        let tasks =
            seq {
                for item in items do
                    Some (Task.Run<'b>(fun () -> f item))
                None   // so the last task has a successor
            }
        Seq.pairwise tasks   // requesting a task starts the next one
            |> Seq.choose fst

    /// Breaks the given samples into randomized batches.
    let private createBatches
        settings (indexPairs : ArraySegment<_>)
        (sampleStores : AdvantageSampleStoreGroup) =

        let batchSize = settings.TrainingBatchSize
        let subBatchSize = settings.TrainingSubBatchSize

            // randomize index pairs into batches and sub-batches
        let indexPairBatches =
            Random.Shared.Shuffle(indexPairs.AsSpan())          // shuffle in place to reduce memory consumption
            indexPairs
                |> Seq.chunkBySize subBatchSize                 // e.g. sub-batches of 10,000 rows each
                |> Seq.chunkBySize (batchSize / subBatchSize)   // e.g. each batch contains 500,000 / 10,000 = 50 sub-batches

            // stream samples, reading each batch while the previous one trains
        indexPairBatches
            |> startAhead
                (Array.map (SubBatch.read settings sampleStores))
            |> Seq.map (fun task ->
                let stopwatch = Stopwatch.StartNew()   // includes any wait for the batch to be read
                let batch : Batch = task.Result
                batch, stopwatch)

    /// Mean and total weight of the given (value, weight) pairs.
    let private weightedMean pairs =
        let totalWeight = Array.sumBy snd pairs
        let total =
            Array.sumBy (fun (value : float32, weight : int) ->
                value * float32 weight)
                pairs
        (total / float32 totalWeight), totalWeight

    /// Game-level regrets are changes in a chance of winning, about
    /// 1/80 the size of deal-level regrets in points. Scaling them
    /// to percentage points suits the hyperparameters tuned for
    /// deal level. Play is unaffected, because regret matching
    /// ignores the scale of advantages.
    let private regretScale settings =
        if settings.GameLevelPayoff then 100f else 1f

    /// Computes loss for the given samples.
    (*
     * Performance optimization: Unpacked encodings are large, so
     * it takes too long to unpack them on the CPU and then move
     * them to the GPU. Instead, we move the packed encodings
     * to the GPU and unpack them there. Regrets are small, so
     * they can be unpacked on the CPU before moving them.
     *)
    let private getLoss settings model (samples : SubBatch)
        (criterion : Loss<Tensor, Tensor, Tensor>) =

            // move encodings to GPU, and unpack them there
        let n = int64 samples.Length
        use packed =
            tensor(
                samples.Encodings,
                ReadOnlySpan [|
                    n
                    int64 Encoding.packedSize
                |],
                device = settings.Device)
        use inputs = Encoding.unpackMany packed

            // move unpacked regrets to GPU
        use targets =
            tensor(
                samples.Regrets,
                ReadOnlySpan [| n; int64 Model.outputSize |],
                device = settings.Device)

            // move weights to GPU
        use weights =
            tensor(
                samples.Weights,
                ReadOnlySpan [| n; 1L |],
                device = settings.Device)

            // compute loss
        use outputs = inputs --> model
        use regretScale =
            (regretScale settings).ToScalar()   // named, so not finalized during the call (see https://github.com/dotnet/TorchSharp/issues/1583)
        use scaled = targets.mul(regretScale)   // instead of `targets * regretScale settings`
        use outputs' = weights * outputs
        use targets' = weights * scaled
        criterion.forward(outputs', targets')

    /// Trains the given model on the given sub-batch of data,
    /// and answers its mean loss.
    let private trainSubBatch
        settings model samples criterion =

            // compute loss for this sub-batch
        use rawLoss = getLoss settings model samples criterion

            // scale loss to batch size
        let scale =
            float32 samples.Length
                / float32 settings.TrainingBatchSize
        use scale = scale.ToScalar()          // named, so not finalized during the call (see https://github.com/dotnet/TorchSharp/issues/1583)
        use scaledLoss = rawLoss.mul(scale)   // instead of `rawLoss * scale`

            // backward pass on scaled loss, so accumulated gradients are the batch's
        scaledLoss.backward()

        rawLoss.item<float32>()

    /// Trains the given model on the given batch of data
    /// using gradient accumulation.
    /// https://chat.deepseek.com/a/chat/s/2f688262-70d6-4fb9-a05e-c230fa871f83
    let private trainBatch settings model (batch : Batch) criterion
        (optimizer : Optimizer) =

            // clear gradients
        optimizer.zero_grad()

            // train sub-batches
        let loss, nSamples =
            weightedMean [|
                for samples in batch do
                    trainSubBatch settings model samples criterion,
                    samples.Length
            |]

            // optimize
        use _ = optimizer.step()

        loss, nSamples

    /// Computes mean loss on the given sub-batches, with the model in
    /// evaluation mode.
    let private getHoldoutLoss
        settings (model : AdvantageModel) subBatches criterion =

        model.eval()   // no dropout
        use _ = torch.no_grad()

        let loss, _ =
            weightedMean [|
                for subBatch in subBatches do
                    use loss =
                        getLoss settings model subBatch criterion
                    loss.item<float32>(), subBatch.Length
            |]

        model.train()   // back to training
        loss

    /// Evaluates the given model by playing it against a
    /// standard.
    let evaluate settings (model : AdvantageModel) =

            // copy model to CPU for stability and performance
        use cpuModel =
            assert(model.IsGameLevel = settings.GameLevelPayoff)
            new AdvantageModel(
                settings.GameLevelPayoff,
                settings.HiddenSize,
                settings.NumHiddenLayers,
                settings.DropoutRate,
                TorchSharp.torch.CPU)
        model.state_dict()
            |> cpuModel.load_state_dict
            |> ignore
        cpuModel.eval()

            // run tournament using CPU model
        Tournament.runSeeded
            0
            settings.NumEvaluationGames
            (fun _ -> Killer.player)
            (Strategy.createPlayerSeeded cpuModel)

    /// Trains the given model using the given samples.
    let train
        settings
        (sampleStores : AdvantageSampleStoreGroup)
        (model : AdvantageModel) =

            // index samples
        let indexPairs = indexSamples sampleStores
        Array.randomShuffleInPlace indexPairs   // shuffle in place to reduce memory consumption

            // split samples into holdout vs. training
        let nHoldout = min 1_000_000 (indexPairs.Length / 100)   // hold out no more than 1% of samples
        let holdoutPairs = indexPairs[0 .. nHoldout - 1]
        let trainingPairs =
            ArraySegment(indexPairs, nHoldout, indexPairs.Length - nHoldout)

            // prepare holdout samples
        let holdoutSubBatches =
            holdoutPairs
                |> Array.chunkBySize settings.TrainingSubBatchSize
                |> Array.map (SubBatch.read settings sampleStores)

            // train model
        use optimizer =
            Adam(
                model.parameters(),
                settings.LearningRate)
        use criterion = MSELoss()
        model.train()
        for epoch = 1 to settings.NumTrainingEpochs do

                // reshuffle samples for each epoch
            let batches =
                createBatches
                    settings
                    trainingPairs
                    sampleStores

                // train epoch
            let loss, _ =
                weightedMean [|
                    for iBatch, (batch, stopwatch) in Seq.indexed batches do
                        trainBatch
                            settings model batch criterion optimizer
                        let seconds =
                            float32 stopwatch.ElapsedMilliseconds / 1000f
                        settings.Writer.add_scalar(
                            $"advantage training time/iter%03d{sampleStores.Iteration}/epoch%03d{epoch}",
                            seconds, iBatch)
                |]
            settings.Writer.add_scalar(
                $"advantage loss/iter%03d{sampleStores.Iteration}",
                loss, epoch)

                // evaluate holdout samples
            let loss =
                getHoldoutLoss settings model holdoutSubBatches criterion
            settings.Writer.add_scalar(
                $"holdout loss/iter%03d{sampleStores.Iteration}",
                loss, epoch)

                // save model
            let path =
                let level =
                    if settings.GameLevelPayoff then "Game"
                    else "Deal"
                Path.Combine(
                    settings.ModelDirPath,
                    $"AdvantageModel-{level}-i%03d{sampleStores.Iteration}-e%03d{epoch}.pt")
            model.save(path) |> ignore

                // evaluate model
            let winRate = evaluate settings model
            if settings.Verbose then
                printfn $"Epoch {epoch} tournament win rate: %0.5f{winRate}"
            settings.Writer.add_scalar(
                $"tournament win rate/iter%03d{sampleStores.Iteration}", winRate, epoch)

        model.eval()
