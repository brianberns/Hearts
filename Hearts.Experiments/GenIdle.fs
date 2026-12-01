namespace Hearts.Experiments

open System
open System.Diagnostics
open System.IO
open System.Threading
open System.Threading.Tasks

open Hearts
open Hearts.Generate
open Hearts.Learn
open Hearts.Model

/// Measures where the time goes in a Hearts.Generate deal batch, with a real model on the GPU: an
/// instrumented copy of Program's batch loop and of Inference.complete and its pipeline, as of 7dd48ae
/// (refresh it if those change). Each batch's wall time is split into phases run by the main thread,
/// with the CPU time the process used in each; the time the GPU is busy (inside getAdvantageData) and
/// the garbage collector's work are summed too.
module GenIdle =

    /// Wall time and process CPU time, by phase.
    type private Phases() =
        let wall = Collections.Generic.Dictionary<string, TimeSpan>()
        let cpu = Collections.Generic.Dictionary<string, TimeSpan>()
        let proc = Process.GetCurrentProcess()
        member _.Time name (f : unit -> 'a) =
            proc.Refresh()
            let cpu0 = proc.TotalProcessorTime
            let sw = Stopwatch.StartNew()
            let result = f ()
            sw.Stop()
            proc.Refresh()
            let add (d : Collections.Generic.Dictionary<_, TimeSpan>) t =
                d[name] <- (match d.TryGetValue name with | true, v -> v | _ -> TimeSpan.Zero) + t
            add wall sw.Elapsed
            add cpu (proc.TotalProcessorTime - cpu0)
            result
        member _.Wall = wall
        member _.Cpu = cpu

    let mutable private gpuTicks = 0L      // time inside getAdvantageData (the GPU is busy)
    let mutable private packTicks = 0L     // wall time of each chunk's packing, summed
    let mutable private finishTicks = 0L   // wall time of each chunk's strategies from advantages, summed
    let mutable private numChunks = 0
    let mutable private numCalls = 0
    let mutable private numInfoSets = 0L

    /// How to encode: "current" (Encoding.encode) or "fill" (EncodeFill.encode, the single-array
    /// prototype).
    let mutable private encoder = "current"

    /// How to run inference: "pipelined" (as Inference does) or "serial" (one chunk after another, as
    /// before 9b8e345).
    let mutable private inference = "pipelined"

    /// AdvantageModel.pack, with the chosen encoder, timed.
    let private pack isGameLevel (infoSets : InformationSet[]) =
        let encode =
            match encoder with
                | "current" -> Encoding.encode
                | "fill" -> EncodeFill.encode
                | _ -> failwith $"Unknown encoder: {encoder}"
        let sw = Stopwatch.StartNew()
        let packed =
            infoSets
                |> Array.Parallel.map (fun infoSet ->
                    let infoSet =
                        if isGameLevel then infoSet
                        else { infoSet with GameScore = Score.zero }
                    infoSet |> encode |> Encoding.pack)
                |> Array.concat
        Interlocked.Add(&packTicks, sw.Elapsed.Ticks) |> ignore
        packed

    /// Strategy.getAdvantageData, timed as GPU-busy time.
    let private getAdvantageData (chunk : InformationSet[]) packed model =
        let sw = Stopwatch.StartNew()
        let data = Strategy.getAdvantageData chunk.Length packed model
        Interlocked.Add(&gpuTicks, sw.Elapsed.Ticks) |> ignore
        data

    /// Strategy.fromAdvantageData, timed.
    let private fromAdvantageData chunk data =
        let sw = Stopwatch.StartNew()
        let result = Strategy.fromAdvantageData chunk data
        Interlocked.Add(&finishTicks, sw.Elapsed.Ticks) |> ignore
        result

    /// Inference's pipeline, or one chunk after another.
    let private pipeline (model : AdvantageModel) (chunks : InformationSet[][]) =
        numChunks <- numChunks + chunks.Length
        if Array.isEmpty chunks then Array.empty
        else
            let isGameLevel = model.IsGameLevel   // read once: it waits for the GPU
            match inference with
                | "pipelined" ->
                    let startPacking iChunk =
                        Task.Run(fun () -> pack isGameLevel chunks[iChunk])
                    let finishings, _ =
                        (startPacking 0, Array.indexed chunks)
                            ||> Array.mapFold (fun packing (i, chunk) ->
                                let packed = packing.Result
                                let nextPacking =
                                    if i + 1 < chunks.Length then startPacking (i + 1)
                                    else Task.FromResult Array.empty
                                let data = getAdvantageData chunk packed model
                                let finishing = Task.Run(fun () -> fromAdvantageData chunk data)
                                finishing, nextPacking)
                    finishings |> Array.collect _.Result
                | "serial" ->
                    chunks |> Array.collect (fun chunk ->
                        let data = getAdvantageData chunk (pack isGameLevel chunk) model
                        fromAdvantageData chunk data)
                | _ -> failwith $"Unknown inference: {inference}"

    let private map2 f a b = Array.zip a b |> Array.Parallel.map (fun (x, y) -> f x y)

    let private replace chooser fromItems (toItems : _[]) =
        let result, n =
            (0, fromItems)
                ||> Array.mapFold (
                    Array.mapFold (fun i fromItem ->
                        match chooser fromItem with
                            | Some toItem -> toItem, i
                            | None -> toItems[i], i + 1))
        assert(n = toItems.Length)
        result

    let private getComp = function
        | Complete comp -> comp
        | _ -> failwith "Unexpected"

    /// Inference.complete, by phase.
    let private complete (phases : Phases) chunkSize model (nodes : Node[]) =
        let rec loop nodeArrays =
            if Array.isEmpty nodeArrays then Array.empty
            else
                let infoSets, conts =
                    phases.Time "bookkeeping (serial)" (fun () ->
                        nodeArrays |> Seq.concat
                            |> Seq.choose (function
                                | GetStrategy gs -> Some (gs.InformationSet, gs.Continuation)
                                | _ -> None)
                            |> Seq.toArray |> Array.unzip)
                numCalls <- numCalls + 1
                numInfoSets <- numInfoSets + int64 infoSets.Length
                let strategies =
                    phases.Time "strategies (pipeline)" (fun () ->
                        infoSets |> Array.chunkBySize chunkSize |> pipeline model)
                let batch = phases.Time "continuations (parallel)" (fun () -> map2 (|>) strategies conts)
                let nonInitial, childArrays, conts =
                    phases.Time "bookkeeping (serial)" (fun () ->
                        let nonInitial = (nodeArrays, batch) ||> replace (function GetStrategy _ -> None | n -> Some n)
                        let childArrays, conts =
                            nonInitial |> Seq.concat
                                |> Seq.choose (function
                                    | GetUtility gu -> Some (gu.Children, gu.Continuation)
                                    | _ -> None)
                                |> Seq.toArray |> Array.unzip
                        nonInitial, childArrays, conts)
                let comps = loop childArrays
                let comps = phases.Time "bookkeeping (serial)" (fun () -> comps |> Array.map (Array.map getComp))
                let done' = phases.Time "continuations (parallel)" (fun () -> map2 (|>) comps conts)
                phases.Time "bookkeeping (serial)" (fun () ->
                    (nonInitial, done') ||> replace (function GetUtility _ -> None | n -> Some n))
        let result = loop [| nodes |]
        phases.Time "bookkeeping (serial)" (fun () ->
            result |> Array.exactlyOne |> Array.collect (getComp >> _.Samples))

    let run modelPath numBatches encoderName inferenceName =
        encoder <- encoderName
        inference <- inferenceName
        printfn $"encoder: {encoder}, inference: {inference}"
        let model =
            let settings = Settings.create false Unchecked.defaultof<_>
            AdvantageModel.load settings.HiddenSize settings.NumHiddenLayers settings.Device modelPath
        let isGameLevel = model.IsGameLevel
        let settings = Settings.create isGameLevel Unchecked.defaultof<_>
        printfn $"{Path.GetFileName modelPath}: game level {isGameLevel}, {settings.DealBatchSize} deals per batch, inference chunks of {settings.InferenceBatchSize}, {Environment.ProcessorCount} logical cores"
        let path = Path.Combine(Path.GetTempPath(), $"genidle-{Guid.NewGuid()}.bin")
        use state = AdvantageState.create (Some model) (AdvantageSampleStore.create 3 path)

        let rng = Random(0)
        let games =
            Seq.initInfinite (fun _ -> GameScore.generate settings.Rules rng)
                |> Seq.collect (Seq.mapi (fun iDeal score ->
                    let dealer = enum<Seat> (iDeal % Seat.numSeats)
                    let dir = enum<ExchangeDirection> (iDeal % ExchangeDirection.numDirections)
                    Game.create (OpenDeal.fromDeck dealer dir (PlayingCards.Deck.shuffle rng)) score))
                |> Seq.chunkBySize settings.DealBatchSize
                |> Seq.take (numBatches + 1)
                |> Seq.toArray

        let phases = Phases()
        let mutable gcPause0 = TimeSpan.Zero
        let mutable alloc0 = 0L
        let mutable gcCount0 = (0, 0, 0)
        let total = Stopwatch()
        for iBatch, batch in Seq.indexed games do
            if iBatch = 1 then      // the first batch warms up the GPU and the JIT; leave it out
                gpuTicks <- 0L; packTicks <- 0L; finishTicks <- 0L
                numChunks <- 0; numCalls <- 0; numInfoSets <- 0L
                gcPause0 <- GC.GetTotalPauseDuration()
                alloc0 <- GC.GetTotalAllocatedBytes()
                gcCount0 <- GC.CollectionCount(0), GC.CollectionCount(1), GC.CollectionCount(2)
                phases.Wall.Clear(); phases.Cpu.Clear()
            total.Restart()
            let samples =
                let roots =
                    phases.Time "roots (parallel)" (fun () ->
                        batch |> Array.Parallel.mapi (fun i game ->
                            Traverse.traverse settings state (Random(1000 * iBatch + i)) game))
                complete phases settings.InferenceBatchSize model roots
            phases.Time "append to store" (fun () -> AdvantageSampleStore.appendSamples samples state.SampleStore)
            total.Stop()
            printfn $"  batch {iBatch}: {total.Elapsed.TotalSeconds:F1} s, {samples.Length} samples"

        let nb = float numBatches
        let wallTotal = phases.Wall.Values |> Seq.sumBy _.TotalSeconds
        let gpu = TimeSpan(gpuTicks).TotalSeconds
        printfn $"{numBatches} batches after the first: {wallTotal / nb:F2} s each; {numCalls / numBatches} calls for strategies per batch, {numChunks / numBatches} chunks, {numInfoSets / int64 numBatches} info sets"
        printfn "  phase                      wall s/batch   share  cores"
        for KeyValue(name, wall) in phases.Wall |> Seq.sortByDescending (fun kv -> kv.Value) do
            let w = wall.TotalSeconds
            printfn $"  {name,-26} {w / nb,12:F2} {100.0 * w / wallTotal,6:F1}%% {phases.Cpu[name].TotalSeconds / w,6:F1}"
        printfn $"  GPU busy (in getAdvantageData): {gpu / nb:F2} s/batch, {100.0 * gpu / wallTotal:F1}%% of the batch"
        printfn $"  GPU idle: {(wallTotal - gpu) / nb:F2} s/batch, {100.0 * (wallTotal - gpu) / wallTotal:F1}%%"
        printfn $"  packing {TimeSpan(packTicks).TotalSeconds / nb:F2} s/batch, strategies from advantages {TimeSpan(finishTicks).TotalSeconds / nb:F2} s/batch (wall, summed over chunks)"
        let pipeWall = phases.Wall["strategies (pipeline)"].TotalSeconds
        printfn $"  inside the pipeline, CPU work the GPU waits for: {(pipeWall - gpu) / nb:F2} s/batch"
        let g0, g1, g2 = gcCount0
        printfn $"  GC: paused {(GC.GetTotalPauseDuration() - gcPause0).TotalSeconds / nb:F2} s/batch, allocated {float (GC.GetTotalAllocatedBytes() - alloc0) / 1e9 / nb:F1} GB/batch, collections gen0 {(GC.CollectionCount(0) - g0) / numBatches} gen1 {(GC.CollectionCount(1) - g1) / numBatches} gen2 {(GC.CollectionCount(2) - g2) / numBatches} per batch"
        state.Dispose()
        File.Delete path
