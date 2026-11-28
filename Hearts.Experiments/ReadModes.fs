/// Why scattered sample reads are slow: the same random reads of the stores in the given folder, through
/// handles opened in different ways. Uncached reads come first, before anything has read the stores
/// through the file cache, and again at the end, after cached reads.
module Hearts.Experiments.ReadModes

open System
open System.Diagnostics
open System.IO
open System.Runtime.InteropServices
open System.Threading
open System.Threading.Tasks

open Microsoft.Win32.SafeHandles

/// A store's layout (Hearts.Learn/Store.fs).
let private headerSize = 8L
let private sampleSize = 208

/// The drive's page size, to which uncached reads must be aligned.
let private pageSize = 4096L

/// Windows' FILE_FLAG_NO_BUFFERING, which .NET accepts but doesn't name.
let private noBuffering = enum<FileOptions> 0x20000000

/// A buffer of the given size whose start is aligned to a page.
let private alignedBuffer size =
    let buffer = GC.AllocateUninitializedArray<byte>(size + int pageSize, pinned = true)
    let address = Marshal.UnsafeAddrOfPinnedArrayElement(buffer, 0).ToInt64()
    buffer, int ((pageSize - address % pageSize) % pageSize)

/// The pages to read for the given sample, uncached: their offset and length.
let private alignedRange iSample =
    let start = headerSize + iSample * int64 sampleSize
    let alignedStart = start &&& ~~~(pageSize - 1L)
    let alignedFinish = (start + int64 sampleSize + pageSize - 1L) &&& ~~~(pageSize - 1L)
    alignedStart, int (alignedFinish - alignedStart)

let run folder nSamples =
    let paths = Directory.GetFiles(folder, "AdvantageSamples-*.bin") |> Array.sort
    let counts = paths |> Array.map (fun path -> (FileInfo(path).Length - headerSize) / int64 sampleSize)
    let starts = Array.scan (+) 0L counts
    let rng = Random(1)

    /// Samples at random from all the stores: (store, sample).
    let randomSamples () =
        Array.init nSamples (fun _ ->
            let iSample = rng.NextInt64(starts[starts.Length - 1])
            let k = Array.BinarySearch(starts, iSample)
            let iStore = if k >= 0 then k else ~~~k - 1
            struct (iStore, iSample - starts[iStore]))

    let report label (stopwatch : Stopwatch) =
        printfn "  %-62s %9.0f reads/s" label (float nSamples / stopwatch.Elapsed.TotalSeconds)

    /// Reads the samples on the given number of threads, each read by the given function, which is
    /// passed the thread's number.
    let onThreads label nThreads (read : int -> int -> int64 -> unit) =
        let samples = randomSamples ()
        let next = [| -1 |]
        let stopwatch = Stopwatch.StartNew()
        let threads =
            Array.init nThreads (fun iThread ->
                Thread(fun () ->
                    let mutable i = Interlocked.Increment(&next[0])
                    while i < samples.Length do
                        let struct (iStore, iSample) = samples[i]
                        read iThread iStore iSample
                        i <- Interlocked.Increment(&next[0])))
        for thread in threads do thread.Start()
        for thread in threads do thread.Join()
        report label stopwatch

    /// Reads the samples uncached, with the given number of reads in flight on the given handles, one
    /// per store.
    let uncachedAsync label inFlight (handles : SafeFileHandle[]) =
        let samples = randomSamples ()
        let next = [| -1 |]
        let takeNext () = Interlocked.Increment(&next[0])
        let stopwatch = Stopwatch.StartNew()
        let worker () =
            task {
                let buffer, align = alignedBuffer (int (2L * pageSize))
                let mutable i = takeNext ()
                while i < samples.Length do
                    let struct (iStore, iSample) = samples[i]
                    let offset, length = alignedRange iSample
                    let! _ = RandomAccess.ReadAsync(handles[iStore], buffer.AsMemory(align, length), offset)
                    i <- takeNext ()
            }
        Task.WaitAll(Array.init inFlight (fun _ -> worker () :> Task))
        report label stopwatch

    let openAll options = paths |> Array.map (fun path -> File.OpenHandle(path, FileMode.Open, FileAccess.Read, FileShare.Read, options))
    let nThreads = 32

    printfn $"{paths.Length} stores, {nSamples:N0} random reads per test, {nThreads} threads or 64 reads in flight"
    printfn "Uncached, before any cached read:"
    let asyncUncached = openAll (FileOptions.Asynchronous ||| noBuffering)
    uncachedAsync "async handle per store, 64 in flight" 64 asyncUncached
    let syncUncached = openAll noBuffering
    let buffers = Array.init nThreads (fun _ -> alignedBuffer (int (2L * pageSize)))
    onThreads "blocking, one handle per store shared by all threads" nThreads (fun iThread iStore iSample ->
        let buffer, align = buffers[iThread]
        let offset, length = alignedRange iSample
        RandomAccess.Read(syncUncached[iStore], buffer.AsSpan(align, length), offset) |> ignore)
    let perThread = Array.init nThreads (fun _ -> openAll noBuffering)
    onThreads "blocking, a handle per store for each thread" nThreads (fun iThread iStore iSample ->
        let buffer, align = buffers[iThread]
        let offset, length = alignedRange iSample
        RandomAccess.Read(perThread[iThread][iStore], buffer.AsSpan(align, length), offset) |> ignore)

    printfn "Cached (208 bytes per read, through the file cache, as the trainer reads):"
    let cachedBuffers = Array.init nThreads (fun _ -> Array.zeroCreate<byte> sampleSize)
    let syncCached = openAll FileOptions.None
    onThreads "blocking, one handle per store shared by all threads (trainer)" nThreads (fun iThread iStore iSample ->
        RandomAccess.Read(syncCached[iStore], cachedBuffers[iThread], headerSize + iSample * int64 sampleSize) |> ignore)
    let perThreadCached = Array.init nThreads (fun _ -> openAll FileOptions.None)
    onThreads "blocking, a handle per store for each thread" nThreads (fun iThread iStore iSample ->
        RandomAccess.Read(perThreadCached[iThread][iStore], cachedBuffers[iThread], headerSize + iSample * int64 sampleSize) |> ignore)
    let asyncCached = openAll FileOptions.Asynchronous
    onThreads "blocking calls on one async handle per store" nThreads (fun iThread iStore iSample ->
        RandomAccess.Read(asyncCached[iStore], cachedBuffers[iThread], headerSize + iSample * int64 sampleSize) |> ignore)

    printfn "Uncached again, after cached reads:"
    uncachedAsync "async handle per store, 64 in flight" 64 asyncUncached
    onThreads "blocking, a handle per store for each thread" nThreads (fun iThread iStore iSample ->
        let buffer, align = buffers[iThread]
        let offset, length = alignedRange iSample
        RandomAccess.Read(perThread[iThread][iStore], buffer.AsSpan(align, length), offset) |> ignore)

    for handles in [ asyncUncached; syncUncached; syncCached; asyncCached ] @ List.ofArray perThread @ List.ofArray perThreadCached do
        for handle in handles do handle.Dispose()
