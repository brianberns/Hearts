/// Checks AdvantageSampleStore.readPacked and unpackEncodings against readSample, on the CPU: every input,
/// regret and weight of random samples from the stores in the given folder, and how fast each reads.
module Hearts.Experiments.PackCheck

open System
open System.Diagnostics
open System.IO

open TorchSharp
open FSharp.Core.Operators

open Hearts.Model
open Hearts.Learn

let run folder nSamples =
    let stores =
        Directory.GetFiles(folder, "AdvantageSamples-*.bin")
            |> Array.sort
            |> Array.map AdvantageSampleStore.openRead
    let rng = Random(2)
    let pairs () =
        Array.init nSamples (fun _ ->
            let iStore = rng.Next(stores.Length)
            struct (iStore, rng.NextInt64(stores[iStore].Count)))

        // packed, as the trainer reads them
    let readPacked (pairs : struct (int * int64)[]) =
        let encodings = Array.zeroCreate<byte> (pairs.Length * AdvantageSampleStore.packedEncodingSize)
        let regrets = Array.zeroCreate<float32> (pairs.Length * Model.outputSize)
        let weights = Array.zeroCreate<float32> pairs.Length
        pairs
            |> Array.Parallel.iteri (fun iRow (struct (iStore, iSample)) ->
                AdvantageSampleStore.readPacked iSample encodings regrets iRow stores[iStore]
                weights[iRow] <- sqrt (float32 stores[iStore].Iteration))
        encodings, regrets, weights

        // check
    let check = pairs ()
    let encodings, regrets, weights = readPacked check
    use packed =
        torch.tensor(encodings, ReadOnlySpan [| int64 nSamples; int64 AdvantageSampleStore.packedEncodingSize |])
    use inputs = AdvantageSampleStore.unpackEncodings packed
    let shape = inputs.shape
    let inputs' = inputs.contiguous().data<float32>().ToArray()
    let mismatches =
        check
            |> Array.indexed
            |> Array.Parallel.map (fun (iRow, struct (iStore, iSample)) ->
                let sample = stores[iStore][iSample]
                let flags = Encoding.toFloat32Array sample.Encoding
                let ok =
                    flags = inputs'[iRow * Model.inputSize .. (iRow + 1) * Model.inputSize - 1]
                        && Seq.toArray sample.Regrets = regrets[iRow * Model.outputSize .. (iRow + 1) * Model.outputSize - 1]
                        && weights[iRow] = sqrt (float32 sample.Iteration)
                if ok then 0 else 1)
            |> Array.sum
    printfn $"unpacked inputs: {shape[0]} x {shape[1]}"
    printfn $"{mismatches} mismatches in {nSamples:N0} samples (inputs, regrets and weights vs readSample)"

        // speed
    let time label f =
        let stopwatch = Stopwatch.StartNew()
        f () |> ignore
        printfn "  %-40s %9.0f samples/s" label (float nSamples / stopwatch.Elapsed.TotalSeconds)
    time "readSample" (fun () ->
        let pairs = pairs ()
        pairs |> Array.Parallel.map (fun struct (iStore, iSample) -> stores[iStore][iSample]))
    time "readPacked" (fun () -> readPacked (pairs ()))
    for store in stores do store.Dispose()
