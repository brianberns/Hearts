/// How well advantage models fit the regrets in the stores in the given folder, by the leader's game
/// score: MSE against predicting zero, correlation, and how often the model's best legal action is the
/// target's best. A legal action is one with a stored regret. Runs on the CPU.
module Hearts.Experiments.FitCheck

open System
open System.IO

open TorchSharp
open FSharp.Core.Operators

open Hearts.Model
open Hearts.Learn

/// Where the game score starts in an encoding, and its thermometer width per seat (Encoding.fs).
let private gameScoreStart = Model.inputSize - 4 * Encoding.gameScoreCap

/// Runs the check on the stores given as a folder or a list of store files and folders, separated by ";".
let run (storesArg : string) nSamples (modelPaths : string[]) =
    let stores =
        storesArg.Split(';', StringSplitOptions.RemoveEmptyEntries)
            |> Array.collect (fun path ->
                if Directory.Exists path then Directory.GetFiles(path, "AdvantageSamples-*.bin") |> Array.sort
                else [| path |])
            |> Array.map AdvantageSampleStore.openRead
    let rng = Random(5)
    let pairs = Array.init nSamples (fun _ -> let i = rng.Next(stores.Length) in struct (i, rng.NextInt64(stores[i].Count)))
    let encodings = Array.zeroCreate<byte> (nSamples * Encoding.packedSize)
    let targets = Array.zeroCreate<float32> (nSamples * Model.outputSize)
    pairs |> Array.Parallel.iteri (fun iRow (struct (iStore, iSample)) ->
        AdvantageSampleStore.readPacked iSample encodings targets iRow stores[iStore])
    for store in stores do store.Dispose()
    use packed = torch.tensor(encodings, ReadOnlySpan [| int64 nSamples; int64 Encoding.packedSize |])
    use inputs = Encoding.unpackMany packed
    let flags = inputs.contiguous().data<float32>().ToArray()

        // leader's game score, binned by 20
    let bin iRow =
        let leader =
            Array.init 4 (fun s ->
                let start = iRow * Model.inputSize + gameScoreStart + s * Encoding.gameScoreCap
                Seq.sum flags[start .. start + Encoding.gameScoreCap - 1] |> int)
                |> Array.max
        min 5 (leader / 20)
    let bins = Array.init nSamples bin
    let binName b = if b = 5 then "100+" else $"{b * 20}-{b * 20 + 19}"
    let row (a : float32[]) iRow = a[iRow * Model.outputSize .. (iRow + 1) * Model.outputSize - 1]

    for path in modelPaths do
        use model = AdvantageModel.load AdvantageModel.standardHiddenSize 4 torch.CPU path
            // Hearts.Train multiplies game-level regrets by 100 (Trainer.regretScale), so such a model's
            // outputs are 100 times the stored regrets
        let outputScale = if model.IsGameLevel then 100f else 1f
        let outputs =
            use _ = torch.no_grad()
            [| for chunk in 0 .. 5000 .. nSamples - 1 do
                let n = min 5000 (nSamples - chunk)
                use _ = torch.NewDisposeScope()   // keeps the model's intermediate tensors alive (TorchSharp #1583)
                use x = inputs.narrow(0, int64 chunk, int64 n)
                use y = model.forward(x)
                yield! y.contiguous().data<float32>().ToArray() |]
                |> Array.map (fun v -> v / outputScale)
        printfn $"{Path.GetFileName path} (game level: {model.IsGameLevel}, outputs divided by {outputScale})"
        printfn "  %-8s %8s %12s %12s %8s %10s %10s" "leader" "samples" "zero MSE" "model MSE" "corr" "best hit" "by chance"
        for b in -1 .. 5 do
            let rows = [| for i in 0 .. nSamples - 1 do if b < 0 || bins[i] = b then i |]
            if rows.Length > 0 then
                let mutable zero, err, sxy, sxx, syy, hits, chance = 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0
                for i in rows do
                    let t = row targets i
                    let o = row outputs i
                    let legal = [| for j in 0 .. t.Length - 1 do if t[j] <> 0f then j |]
                    for j in 0 .. t.Length - 1 do
                        zero <- zero + float (t[j] * t[j])
                        err <- err + float ((o[j] - t[j]) * (o[j] - t[j]))
                    for j in legal do
                        sxy <- sxy + float (o[j] * t[j]); sxx <- sxx + float (o[j] * o[j]); syy <- syy + float (t[j] * t[j])
                    if legal.Length > 1 then
                        let best (v : float32[]) = legal |> Array.maxBy (fun j -> v[j])
                        if best o = best t then hits <- hits + 1.0
                        chance <- chance + 1.0 / float legal.Length
                let n = float rows.Length
                let k = float Model.outputSize
                printfn "  %-8s %8d %12.7f %12.7f %8.3f %10.3f %10.3f"
                    (if b < 0 then "all" else binName b) rows.Length (zero / n / k) (err / n / k)
                    (sxy / sqrt (sxx * syy)) (hits / n) (chance / n)
