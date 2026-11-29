/// Does the size of the regrets matter to training? Trains the standard advantage network on the same
/// samples from the stores in the given folder with the regrets multiplied by each given scale, and
/// reports, after each epoch, how well it fits held-out samples: MSE as a fraction of predicting zero,
/// correlation, and how often its best legal action is the target's best. Uses the GPU.
module Hearts.Experiments.ScaleCheck

open System
open System.Diagnostics
open System.IO

open TorchSharp
open type torch
open FSharp.Core.Operators

open Hearts.Model
open Hearts.Learn

let run folder nSamples nEpochs (scales : float32[]) =
    let device = torch.CUDA
    let stores =
        Directory.GetFiles(folder, "AdvantageSamples-*.bin") |> Array.sort |> Array.map AdvantageSampleStore.openRead
    let rng = Random(6)
    let pairs = Array.init nSamples (fun _ -> let i = rng.Next(stores.Length) in struct (i, rng.NextInt64(stores[i].Count)))
    let encodings = Array.zeroCreate<byte> (nSamples * AdvantageSampleStore.packedEncodingSize)
    let targets = Array.zeroCreate<float32> (nSamples * Model.outputSize)
    let stopwatch = Stopwatch.StartNew()
    pairs |> Array.Parallel.iteri (fun iRow (struct (iStore, iSample)) ->
        AdvantageSampleStore.readPacked iSample encodings targets iRow stores[iStore])
    for store in stores do store.Dispose()
    printfn $"read {nSamples:N0} samples in {stopwatch.Elapsed.TotalSeconds:F0} s"

    let nHold = 20000
    let nTrain = nSamples - nHold
    use packedAll = torch.tensor(encodings, ReadOnlySpan [| int64 nSamples; int64 AdvantageSampleStore.packedEncodingSize |], device = device)
    use targetsAll = torch.tensor(targets, ReadOnlySpan [| int64 nSamples; int64 Model.outputSize |], device = device)
    use packedTrain = packedAll.narrow(0, 0L, int64 nTrain)
    use targetsTrain = targetsAll.narrow(0, 0L, int64 nTrain)
    use holdInputs = AdvantageSampleStore.unpackEncodings (packedAll.narrow(0, int64 nTrain, int64 nHold))
    let holdTargets = targets[nTrain * Model.outputSize ..]
    let batchSize = 50000L

    for scale in scales do
        torch.manual_seed(7L) |> ignore
        use model = new AdvantageModel(true, AdvantageModel.standardHiddenSize, 4, 0.3, device)
        use optimizer = torch.optim.Adam(model.parameters(), 0.001)
        use criterion = torch.nn.MSELoss()
        printfn $"scale {scale}"
        printfn "  %5s %10s %12s %8s %9s %9s %8s" "epoch" "train loss" "MSE / zero" "corr" "best hit" "chance" "seconds"
        for epoch in 1 .. nEpochs do
            let stopwatch = Stopwatch.StartNew()
            model.train()
            use perm = torch.randperm(int64 nTrain, device = device)
            let mutable lossSum, nBatches = 0.0, 0
            for start in 0L .. batchSize .. int64 nTrain - 1L do
                let n = min batchSize (int64 nTrain - start)
                use idx = perm.narrow(0, start, n)
                use packed = packedTrain.index_select(0, idx)
                use inputs = AdvantageSampleStore.unpackEncodings packed
                use raw = targetsTrain.index_select(0, idx)
                use t = raw * scale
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
                use y = model.forward(holdInputs)
                use y' = y / scale
                use cpu = y'.cpu()
                cpu.data<float32>().ToArray()
            let mutable zero, err, sxy, sxx, syy, hits, chance = 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0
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
            printfn "  %5d %10.6g %12.4f %8.3f %9.3f %9.3f %8.1f"
                epoch (lossSum / float nBatches) (err / zero) (sxy / sqrt (sxx * syy))
                (hits / float nHold) (chance / float nHold) stopwatch.Elapsed.TotalSeconds
