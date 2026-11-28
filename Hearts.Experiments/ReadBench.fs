/// How fast Hearts.Train's samples can be read and prepared, stage by stage: the trainer's own path, the
/// drive's limits for scattered and block reads without the file cache, and a pipeline that reads each
/// sample in one call and unpacks its encoding on the GPU.
module Hearts.Experiments.ReadBench

open System
open System.Diagnostics
open System.IO
open System.Runtime.InteropServices
open System.Threading
open System.Threading.Tasks

open Microsoft.Win32.SafeHandles
open TorchSharp
open type torch
open type torch.nn
open FSharp.Core.Operators   // reclaim "float32" and other F# operators

open Hearts.Model
open Hearts.Learn

/// A store's layout, as Hearts.Learn/Store.fs writes it: a header, then fixed-size samples, each a
/// packed encoding (one bit per input, low bit first) and 13 (action, regret) pairs.
let private headerSize = 8L
let private encodingSize = (Model.inputSize + 7) / 8
let private maxActions = 13
let private regretsSize = maxActions * (sizeof<byte> + sizeof<float32>)
let private sampleSize = encodingSize + regretsSize

/// The drive's page size, to which reads without the file cache must be aligned.
let private pageSize = 4096L

/// Hearts.Train's sub-batch and batch sizes.
let private subBatchSize = 50_000
let private batchSize = 500_000

/// Windows' FILE_FLAG_NO_BUFFERING, which .NET accepts but doesn't name.
let private noBuffering = enum<FileOptions> 0x20000000

/// The stores, indexed by sample across all of them.
type private Stores(stores : AdvantageSampleStore[]) =
    let counts = stores |> Array.map _.Count
    let starts = Array.scan (+) 0L counts
    member _.Stores = stores
    member _.Total = starts[starts.Length - 1]
    member _.Count(iStore) = counts[iStore]

    /// The store and index of the given sample, counting across all stores.
    member _.Locate(iSample : int64) =
        let k = Array.BinarySearch(starts, iSample)
        let iStore = if k >= 0 then k else ~~~k - 1
        struct (iStore, iSample - starts[iStore])

/// Samples chosen at random from all the stores, as the trainer's shuffle does.
let private randomSamples (rng : Random) (stores : Stores) n =
    Array.init n (fun _ -> stores.Locate(rng.NextInt64(stores.Total)))

/// Blocks of the given number of consecutive samples, at random, each store in proportion to its size.
let private randomBlocks (rng : Random) (stores : Stores) nBlocks blockSize =
    Array.init nBlocks (fun _ ->
        let struct (iStore, _) = stores.Locate(rng.NextInt64(stores.Total))
        let iSample = rng.NextInt64(stores.Count(iStore) - int64 blockSize + 1L)
        struct (iStore, iSample, blockSize))

/// Runs the given function, answering its result and the seconds it took.
let private time f =
    let stopwatch = Stopwatch.StartNew()
    let result = f ()
    result, stopwatch.Elapsed.TotalSeconds

/// Hearts.Train's SubBatch.to2dArrays, as it is.
let private to2dArrays (samples : AdvantageSample[]) =
    let toInputs (samples : AdvantageSample[]) =
        samples
            |> Array.map (_.Encoding >> Encoding.toFloat32Array)
            |> array2D
    let toTargets (samples : AdvantageSample[]) =
        samples
            |> Array.map _.Regrets
            |> array2D
    let toWeights (samples : AdvantageSample[]) =
        samples
            |> Array.map (_.Iteration >> float32 >> sqrt >> Array.singleton)
            |> array2D
    let arrays =
        Array.Parallel.map (fun f -> f samples)
            [| toInputs; toTargets; toWeights |]
    arrays[0], arrays[1], arrays[2]

/// One sub-batch's forward and backward pass, as Hearts.Train's getLoss and trainSubBatch do it,
/// answering the loss once the GPU has finished.
let private trainStep (model : AdvantageModel) (criterion : Loss<Tensor, Tensor, Tensor>)
    (inputs : Tensor) (targets : Tensor) (weights : Tensor) =
    use outputs = inputs --> model
    use outputs' = weights * outputs
    use targets' = weights * targets
    use loss = criterion.forward(outputs', targets')
    loss.backward()
    model.zero_grad()
    loss.item<float32>()

/// Reads the given blocks (store, first sample, number of samples) without the file cache, with the
/// given number of reads in flight, passing each block's bytes to the given function: the block's index,
/// a buffer, and the offset of the block's first sample in it. Answers the bytes read.
let private readBlocks (handles : SafeFileHandle[]) (blocks : struct (int * int64 * int)[]) inFlight
    (consume : int -> byte[] -> int -> unit) =
    let maxSamples = blocks |> Array.map (fun struct (_, _, n) -> n) |> Array.max
    let next = [| -1 |]
    let takeNext () = Interlocked.Increment(&next[0])
    let totalBytes = [| 0L |]
    let worker () =
        task {
            let bufferSize = int (int64 (maxSamples * sampleSize) + 3L * pageSize)
            let buffer = GC.AllocateUninitializedArray<byte>(bufferSize, pinned = true)
            let address = Marshal.UnsafeAddrOfPinnedArrayElement(buffer, 0).ToInt64()
            let align = int ((pageSize - address % pageSize) % pageSize)
            let mutable bytes = 0L
            let mutable iBlock = takeNext ()
            while iBlock < blocks.Length do
                let struct (iStore, iSample, n) = blocks[iBlock]
                let start = headerSize + iSample * int64 sampleSize
                let finish = start + int64 (n * sampleSize)
                let alignedStart = start &&& ~~~(pageSize - 1L)
                let alignedFinish = (finish + pageSize - 1L) &&& ~~~(pageSize - 1L)
                let length = int (alignedFinish - alignedStart)
                let! nRead =
                    RandomAccess.ReadAsync(handles[iStore], buffer.AsMemory(align, length), alignedStart)
                if int64 nRead < finish - alignedStart then
                    failwith $"Short read: {nRead} bytes at {alignedStart}"
                bytes <- bytes + int64 length
                consume iBlock buffer (align + int (start - alignedStart))
                iBlock <- takeNext ()
            Interlocked.Add(&totalBytes[0], bytes) |> ignore
        }
    let tasks = Array.init inFlight (fun _ -> worker () :> Task)
    Task.WaitAll(tasks)
    totalBytes[0]

/// Copies a sample's packed encoding as it is, and decodes its regrets, into the given row of the
/// given arrays. The regrets' row must be zero.
let private decodeInto (packed : byte[]) (regrets : float32[]) row (source : byte[]) offset =
    Buffer.BlockCopy(source, offset, packed, row * encodingSize, encodingSize)
    let regretsOffset = offset + encodingSize
    for j = 0 to maxActions - 1 do
        let pos = regretsOffset + j * 5
        let regret = BitConverter.ToSingle(source, pos + 1)
        if regret <> 0f then
            regrets[row * Model.outputSize + int source[pos]] <- regret

/// Unpacks a sub-batch's packed encodings on the GPU into rows of 0s and 1s.
let private unpack (masks : Tensor) (packed : Tensor) n =
    use bytes = packed.unsqueeze(-1)
    use bits = bytes.bitwise_and(masks)
    use flags = bits.ne(torch.tensor(0uy, device = packed.device))
    use floats = flags.to_type(ScalarType.Float32)
    use rows = floats.reshape(int64 n, int64 (encodingSize * 8))
    rows.narrow(1, 0L, int64 Model.inputSize)

let private printRate label seconds nSamples extra =
    printfn "  %-52s %9.0f samples/s  %6.2f s/batch%s"
        label (float nSamples / seconds) (seconds * float batchSize / float nSamples) extra

/// Runs the measurements on the stores in the given folder, with the given number of samples for each
/// of the drive's measurements.
let run folder nSamples =
    let paths =
        Directory.GetFiles(folder, "AdvantageSamples-*.bin") |> Array.sort
    printfn $"{paths.Length} stores in {folder}"
    let stores = paths |> Array.map AdvantageSampleStore.openRead |> Stores
    for path, store in Array.zip paths stores.Stores do
        let length = FileInfo(path).Length
        assert((length - headerSize) % int64 sampleSize = 0L)
        assert((length - headerSize) / int64 sampleSize = store.Count)
    printfn $"{stores.Total:N0} samples of {sampleSize} bytes; {Environment.ProcessorCount} logical processors"
    let rng = Random(0)
    let uncached =
        paths
            |> Array.map (fun path ->
                File.OpenHandle(path, FileMode.Open, FileAccess.Read, FileShare.Read,
                    FileOptions.Asynchronous ||| noBuffering))

    let device = torch.CUDA
    use model = new AdvantageModel(true, AdvantageModel.standardHiddenSize, 4, 0.3, device)
    model.train()
    use criterion = MSELoss()
    let nSubBatches = 3
    let nTrainer = nSubBatches * subBatchSize

        // the trainer's path, stage by stage
    printfn ""
    printfn $"The trainer's path ({nSubBatches} sub-batches of {subBatchSize:N0}, file cache in use):"
    let _ =   // warm up the GPU and the JIT
        let samples = randomSamples rng stores 1_000 |> Array.Parallel.map (fun struct (s, i) -> stores.Stores[s][i])
        let inputs, targets, weights = to2dArrays samples
        use inputs = tensor(inputs, device = device)
        use targets = tensor(targets, device = device)
        use weights = tensor(weights, device = device)
        trainStep model criterion inputs targets weights
    let mutable tRead, tConvert, tUpload, tCompute = 0.0, 0.0, 0.0, 0.0
    for _ = 1 to nSubBatches do
        let pairs = randomSamples rng stores subBatchSize
        let samples, t = time (fun () -> pairs |> Array.Parallel.map (fun struct (s, i) -> stores.Stores[s][i]))
        tRead <- tRead + t
        let (inputs, targets, weights), t = time (fun () -> to2dArrays samples)
        tConvert <- tConvert + t
        let (inputs, targets, weights), t =
            time (fun () ->
                tensor(inputs, device = device), tensor(targets, device = device), tensor(weights, device = device))
        tUpload <- tUpload + t
        let _, t = time (fun () -> trainStep model criterion inputs targets weights)
        tCompute <- tCompute + t
        inputs.Dispose(); targets.Dispose(); weights.Dispose()
    printRate "read (readSample, two reads and decoding)" tRead nTrainer ""
    printRate "convert (to2dArrays)" tConvert nTrainer ""
    printRate "upload (tensor from float32[,])" tUpload nTrainer ""
    printRate "forward and backward" tCompute nTrainer ""
    printRate "all four" (tRead + tConvert + tUpload + tCompute) nTrainer ""
    let pairs = randomSamples rng stores subBatchSize |> Array.sortBy (fun struct (s, i) -> (int64 s <<< 40) ||| i)
    let _, t = time (fun () -> pairs |> Array.Parallel.map (fun struct (s, i) -> stores.Stores[s][i]))
    printRate "read, sub-batch sorted by store and sample" t subBatchSize ""
    let pairs = randomSamples rng stores subBatchSize
    let _, t =
        time (fun () ->
            pairs |> Array.Parallel.map (fun struct (s, i) ->
                let buffer = Array.zeroCreate<byte> sampleSize
                RandomAccess.Read(stores.Stores[s].Handle, buffer, headerSize + i * int64 sampleSize)))
    printRate "read, one call per sample, no decoding" t subBatchSize ""

        // the drive without the file cache
    printfn ""
    printfn $"The drive, without the file cache ({nSamples:N0} samples each):"
    for inFlight in [ 1; 4; 16; 64; 256 ] do
        let n = if inFlight = 1 then nSamples / 10 else nSamples
        let blocks = randomBlocks rng stores n 1
        let bytes, t = time (fun () -> readBlocks uncached blocks inFlight (fun _ _ _ -> ()))
        printRate $"one sample per read, {inFlight} in flight" t n
            $"  {float bytes / t / 1e6:F0} MB/s"
    let blocking =
        paths
            |> Array.map (fun path ->
                File.OpenHandle(path, FileMode.Open, FileAccess.Read, FileShare.Read, noBuffering))
    for nThreads in [ 8; 16; 32; 64 ] do
        let blocks = randomBlocks rng stores nSamples 1
        let next = [| -1 |]
        let work () =
            let buffer = GC.AllocateUninitializedArray<byte>(int (3L * pageSize), pinned = true)
            let address = Marshal.UnsafeAddrOfPinnedArrayElement(buffer, 0).ToInt64()
            let align = int ((pageSize - address % pageSize) % pageSize)
            let mutable iBlock = Interlocked.Increment(&next[0])
            while iBlock < blocks.Length do
                let struct (iStore, iSample, _) = blocks[iBlock]
                let start = headerSize + iSample * int64 sampleSize
                let alignedStart = start &&& ~~~(pageSize - 1L)
                let alignedFinish = (start + int64 sampleSize + pageSize - 1L) &&& ~~~(pageSize - 1L)
                RandomAccess.Read(blocking[iStore], buffer.AsSpan(align, int (alignedFinish - alignedStart)), alignedStart)
                    |> ignore
                iBlock <- Interlocked.Increment(&next[0])
        let _, t =
            time (fun () ->
                let threads = Array.init nThreads (fun _ -> Thread(work))
                for thread in threads do thread.Start()
                for thread in threads do thread.Join())
        printRate $"one sample per read, blocking, {nThreads} threads" t nSamples ""
    for handle in blocking do handle.Dispose()
    for blockSize in [ 4; 16; 64; 256; 1024 ] do
        let blocks = randomBlocks rng stores (nSamples / blockSize) blockSize
        let bytes, t = time (fun () -> readBlocks uncached blocks 64 (fun _ _ _ -> ()))
        printRate $"blocks of {blockSize} samples, 64 in flight" t (blocks.Length * blockSize)
            $"  {float bytes / t / 1e6:F0} MB/s"

        // a pipeline that reads each sample once and unpacks its encoding on the GPU
    printfn ""
    printfn $"Packed pipeline: one uncached read per sample, encodings unpacked on the GPU ({nSubBatches} sub-batches):"
    use masks = torch.tensor([| for i in 0 .. 7 -> 1uy <<< i |], device = device).reshape(1L, 1L, 8L)
    let readPacked (blocks : struct (int * int64 * int)[]) inFlight =
        let blockSize = blocks |> Array.map (fun struct (_, _, n) -> n) |> Array.max
        let n = blocks.Length * blockSize
        let packed = Array.zeroCreate<byte> (n * encodingSize)
        let regrets = Array.zeroCreate<float32> (n * Model.outputSize)
        let weights = Array.zeroCreate<float32> n
        readBlocks uncached blocks inFlight (fun iBlock buffer offset ->
            let struct (iStore, _, count) = blocks[iBlock]
            let weight = sqrt (float32 stores.Stores[iStore].Iteration)
            for k = 0 to count - 1 do
                let row = iBlock * blockSize + k
                decodeInto packed regrets row buffer (offset + k * sampleSize)
                weights[row] <- weight)
            |> ignore
        packed, regrets, weights
    let toGpu (packed : byte[], regrets : float32[], weights : float32[]) : Tensor * Tensor * Tensor =
        let n = weights.Length
        use packed = torch.tensor(packed, ReadOnlySpan<int64>([| int64 n; int64 encodingSize |]), device = device)
        let inputs = unpack masks packed n
        let targets = torch.tensor(regrets, ReadOnlySpan<int64>([| int64 n; int64 Model.outputSize |]), device = device)
        let weights = torch.tensor(weights, ReadOnlySpan<int64>([| int64 n; 1L |]), device = device)
        use total = inputs.sum()
        total.item<float32>() |> ignore   // wait for the GPU
        inputs, targets, weights

        // check it against the trainer's decoding
    let check = randomSamples rng stores 2_000
    let inputs, targets, weights =
        check |> Array.map (fun struct (s, i) -> struct (s, i, 1)) |> fun blocks -> readPacked blocks 64 |> toGpu
    let expected = check |> Array.map (fun struct (s, i) -> stores.Stores[s][i])
    let inputs' = inputs.cpu().data<float32>().ToArray()
    let targets' = targets.cpu().data<float32>().ToArray()
    let weights' = weights.cpu().data<float32>().ToArray()
    let mismatches =
        expected
            |> Array.indexed
            |> Array.sumBy (fun (row, sample) ->
                let flags = Encoding.toFloat32Array sample.Encoding
                let ok =
                    Seq.forall2 (=) flags inputs'[row * Model.inputSize .. (row + 1) * Model.inputSize - 1]
                        && Seq.forall2 (=) sample.Regrets targets'[row * Model.outputSize .. (row + 1) * Model.outputSize - 1]
                        && weights'[row] = sqrt (float32 sample.Iteration)
                if ok then 0 else 1)
    printfn $"  check against readSample and to2dArrays: {mismatches} mismatches in {expected.Length:N0} samples"
    inputs.Dispose(); targets.Dispose(); weights.Dispose()

    for blockSize, inFlight in [ 1, 64; 1, 256; 64, 64 ] do
        let mutable tRead, tUpload, tCompute = 0.0, 0.0, 0.0
        for _ = 1 to nSubBatches do
            let blocks = randomBlocks rng stores (subBatchSize / blockSize) blockSize
            let arrays, t = time (fun () -> readPacked blocks inFlight)
            tRead <- tRead + t
            let (inputs, targets, weights), t = time (fun () -> toGpu arrays)
            tUpload <- tUpload + t
            let _, t = time (fun () -> trainStep model criterion inputs targets weights)
            tCompute <- tCompute + t
            inputs.Dispose(); targets.Dispose(); weights.Dispose()
        let label = if blockSize = 1 then "samples" else $"blocks of {blockSize}"
        printfn $"  {label}, {inFlight} in flight:"
        printRate "    read and decode" tRead nTrainer ""
        printRate "    upload and unpack" tUpload nTrainer ""
        printRate "    forward and backward" tCompute nTrainer ""
        printRate "    all three" (tRead + tUpload + tCompute) nTrainer ""

    for handle in uncached do handle.Dispose()
    for store in stores.Stores do store.Dispose()
