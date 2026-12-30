/// Does the size of the regrets matter to training? Trains the standard advantage network on the same
/// samples from the given game-level stores with the regrets evened out by game score (PayoffScale) and
/// then multiplied by each given scale (stores that Hearts.Generate has already scaled are only multiplied).
/// Reports, after each epoch, how well it fits held-out samples: MSE
/// as a fraction of predicting zero, correlation, how often its best legal action is the target's best,
/// and its gain: how much better its choice does than a random legal one, where 1 is the target's best.
/// Uses the GPU.
module Hearts.Experiments.ScaleCheck

open System
open System.Diagnostics
open System.IO

open TorchSharp
open type torch
open FSharp.Core.Operators

open Hearts.Model
open Hearts.Learn

let run (folders : string) nSamples nEpochs (scales : float32[]) =
    let device = torch.CUDA
    let stores =
        folders.Split(';')
            |> Array.collect (fun folder ->
                if File.Exists folder then [| folder |]
                else Directory.GetFiles(folder, "AdvantageSamples-*.bin") |> Array.sort)
            |> Array.map AdvantageSampleStore.openRead
    let rng = Random(6)
    let pairs = Array.init nSamples (fun _ -> let i = rng.Next(stores.Length) in struct (i, rng.NextInt64(stores[i].Count)))
    let encodings = Array.zeroCreate<byte> (nSamples * Encoding.packedSize)
    let targets = Array.zeroCreate<float32> (nSamples * Model.outputSize)
    let areScaled = stores |> Array.map PayoffScale.isScaled
    let stopwatch = Stopwatch.StartNew()
    pairs |> Array.Parallel.iteri (fun iRow (struct (iStore, iSample)) ->
        AdvantageSampleStore.readPacked iSample encodings targets iRow stores[iStore]
        if not areScaled[iStore] then PayoffScale.scaleRow 1f 1.0 encodings targets iRow)
    for store in stores do store.Dispose()
    printfn $"read {nSamples:N0} samples from {stores.Length} stores in {stopwatch.Elapsed.TotalSeconds:F0} s"

    let nHold = min 200000 (nSamples / 10)
    let holdChunk = 50000
    let nTrain = nSamples - nHold
    use packedAll = torch.tensor(encodings, ReadOnlySpan [| int64 nSamples; int64 Encoding.packedSize |], device = device)
    use targetsAll = torch.tensor(targets, ReadOnlySpan [| int64 nSamples; int64 Model.outputSize |], device = device)
    use packedTrain = packedAll.narrow(0, 0L, int64 nTrain)
    use targetsTrain = targetsAll.narrow(0, 0L, int64 nTrain)
    let holdTargets = targets[nTrain * Model.outputSize ..]
    let batchSize = 50000L

    for scale in scales do
        torch.manual_seed(7L) |> ignore
        use model = new AdvantageModel(true, AdvantageModel.standardHiddenSize, 4, 0.1, device)
        use optimizer = torch.optim.Adam(model.parameters(), 0.001)
        use criterion = torch.nn.MSELoss()
        printfn $"scale {scale}"
        printfn "  %5s %10s %12s %8s %9s %9s %8s %8s" "epoch" "train loss" "MSE / zero" "corr" "best hit" "chance" "gain" "seconds"
        for epoch in 1 .. nEpochs do
            let stopwatch = Stopwatch.StartNew()
            model.train()
            use perm = torch.randperm(int64 nTrain, device = device)
            let mutable lossSum, nBatches = 0.0, 0
            for start in 0L .. batchSize .. int64 nTrain - 1L do
                let n = min batchSize (int64 nTrain - start)
                use idx = perm.narrow(0, start, n)
                use packed = packedTrain.index_select(0, idx)
                use inputs = Encoding.unpackMany packed
                use raw = targetsTrain.index_select(0, idx)
                use multiplier = scale.ToScalar()
                use t = raw.mul(multiplier)
                optimizer.zero_grad()
                use outputs = model.forward(inputs)
                use loss = criterion.forward(outputs, t)
                loss.backward()
                use _ = optimizer.step()
                lossSum <- lossSum + float (loss.item<float32>()); nBatches <- nBatches + 1

                // evaluate held-out samples, in unscaled units
            model.eval()
            let outputs =
                use _ = torch.no_grad()
                [|
                    for start in 0 .. holdChunk .. nHold - 1 do
                        let n = min holdChunk (nHold - start)
                        use packed = packedAll.narrow(0, int64 (nTrain + start), int64 n)
                        use inputs = Encoding.unpackMany packed
                        use y = model.forward(inputs)
                        use cpu = y.cpu()
                        cpu.data<float32>().ToArray() |> Array.map (fun value -> value / scale)
                |] |> Array.concat
            let mutable zero, err, sxy, sxx, syy, hits, chance, gained, possible = 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0
            for i in 0 .. nHold - 1 do
                let off = i * Model.outputSize
                let legal = [| for j in 0 .. Model.outputSize - 1 do if holdTargets[off + j] <> 0f then j |]
                for j in 0 .. Model.outputSize - 1 do
                    let t, o = float holdTargets[off + j], float outputs[off + j]
                    zero <- zero + t * t; err <- err + (o - t) * (o - t)
                for j in legal do
                    let t, o = float holdTargets[off + j], float outputs[off + j]
                    sxy <- sxy + o * t; sxx <- sxx + o * o; syy <- syy + t * t
                if legal.Length > 1 then
                    let best (a : float32[]) = legal |> Array.maxBy (fun j -> a[off + j])
                    if best outputs = best holdTargets then hits <- hits + 1.0
                    chance <- chance + 1.0 / float legal.Length
                    let mean = legal |> Array.averageBy (fun j -> float holdTargets[off + j])
                    gained <- gained + float holdTargets[off + best outputs] - mean
                    possible <- possible + float holdTargets[off + best holdTargets] - mean
            printfn "  %5d %10.6g %12.4f %8.3f %9.4f %9.4f %8.4f %8.1f"
                epoch (lossSum / float nBatches) (err / zero) (sxy / sqrt (sxx * syy))
                (hits / float nHold) (chance / float nHold) (gained / possible) stopwatch.Elapsed.TotalSeconds
