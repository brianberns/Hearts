namespace Hearts.Experiments

open System
open System.Diagnostics

open MathNet.Numerics.LinearAlgebra
open TorchSharp

open PlayingCards
open Hearts
open Hearts.Generate
open Hearts.Model

/// Times the CPU steps of Hearts.Generate's batch inference (Strategy.getFromAdvantage and
/// AdvantageModel.getAdvantages) on info sets from random deals, without running the model, to see
/// which serial steps limit sample generation. Also times alternatives: encoding in parallel, and
/// packing encodings to bits for unpacking on the device, as training does.
module InferProf =

    /// Info sets from random play of the given number of deals.
    let private infoSets numDeals =
        let rules = Rules.arena
        let rng = Random(0)
        [|
            for iDeal in 0 .. numDeals - 1 do
                let dealer = enum<Seat> (iDeal % Seat.numSeats)
                let dir = enum<ExchangeDirection> (iDeal % ExchangeDirection.numDirections)
                let deal = OpenDeal.fromDeck dealer dir (Deck.shuffle rng)
                let rec loop (game : Game) =
                    [
                        match DealScore.tryGetPayoff game.Deal with
                            | Some _ -> ()
                            | None ->
                                let infoSet = Game.currentInfoSet rules game
                                let actions = infoSet.LegalActions
                                if actions.Length > 1 then yield infoSet
                                let action = actions[rng.Next(actions.Length)]
                                let deal = OpenDeal.addAction rules infoSet.LegalActionType action game.Deal
                                yield! loop { game with Deal = deal }
                    ]
                yield! loop (Game.create deal Score.zero)
        |]

    let private time name f =
        GC.Collect()
        let sw = Stopwatch.StartNew()
        let result = f ()
        printfn $"  {name,-48} {sw.Elapsed.TotalMilliseconds,9:F0} ms"
        result

    /// Packs an encoding into bytes, 8 inputs each, as AdvantageSampleStore stores it.
    let private packInto (encoding : Encoding) (buf : byte[]) offset =
        for i in 0 .. encoding.Length - 1 do
            if encoding[i] then
                let j = offset + i / 8
                buf[j] <- buf[j] ||| (1uy <<< (i % 8))

    let run numDeals =
        let all = infoSets numDeals
        let n = min all.Length 50_000   // one inference chunk
        let chunk = all[0 .. n - 1]
        printfn $"{all.Length} info sets from {numDeals} deals; timing a chunk of {n}"

        printfn "Before 8bceb92, on one thread:"
        let encodings = time "encode" (fun () -> chunk |> Array.map Encoding.encode)
        let floats = time "toFloat32Array" (fun () -> encodings |> Array.map Encoding.toFloat32Array)
        let grid = time "array2D" (fun () -> array2D floats)
        time "tensor (CPU)" (fun () -> (torch.tensor(grid : float32[,])).Dispose())

            // stand-in for the model's output, and the per-row post-processing that follows it
        let data = Array.init (n * Model.outputSize) (fun i -> float32 ((i * 7919) % 13) - 6f)
        time "rows -> toNarrow -> matchRegrets" (fun () ->
            [|
                for iRow, infoSet in Seq.indexed chunk do
                    let iStart = iRow * Model.outputSize
                    let wide = data[iStart .. iStart + Model.outputSize - 1] |> DenseVector.ofSeq
                    let narrow =
                        infoSet.LegalActions
                            |> Seq.map (Card.toIndex >> Vector.get wide)
                            |> DenseVector.ofSeq
                    let idx = Vector.maxIndex narrow
                    if narrow[idx] > 0f then
                        let clamped = Vector.map (max 0f) narrow
                        clamped / Vector.sum clamped
                    else
                        DenseVector.init narrow.Count (fun i -> if i = idx then 1f else 0f)
            |]) |> ignore

        printfn "Alternatives:"
        time "tensor (CPU) from flat float32[] + shape" (fun () ->
            let flat = Array.concat floats
            use t = torch.tensor(flat : float32[])
            (t.reshape(int64 n, int64 Model.inputSize)).Dispose())
        time "encode, in parallel" (fun () -> chunk |> Array.Parallel.map Encoding.encode) |> ignore
        let packedSize = (Model.inputSize + 7) / 8
        let packed =
            time "encode + pack to bits, in parallel" (fun () ->
                let buf = Array.zeroCreate<byte> (n * packedSize)
                Array.Parallel.iteri (fun i infoSet ->
                    packInto (Encoding.encode infoSet) buf (i * packedSize)) chunk
                buf)
        time "uint8 tensor (CPU) + unpackEncodings" (fun () ->
            use flat = torch.tensor(packed : byte[])
            use t = flat.reshape(int64 n, int64 packedSize)
            (Encoding.unpackMany t).Dispose())
        printfn $"  host bytes per chunk: floats {int64 n * int64 Model.inputSize * 4L / 1_000_000L} MB (twice: jagged + 2D), packed {packed.Length / 1_000_000} MB"

        printfn "Since 8bceb92 (Encoding.pack and unpackMany; the first timing includes JIT warm-up):"
        let packedNow =
            time "encode + Encoding.pack, in parallel, concat" (fun () ->
                chunk |> Array.Parallel.map (Encoding.encode >> Encoding.pack) |> Array.concat)
        time "encode + Encoding.pack, on one thread" (fun () ->
            chunk |> Array.map (Encoding.encode >> Encoding.pack) |> ignore)

            // checks: Encoding.pack against the stores' packing before 8bceb92 (chunks of 8, low bit
            // first), and unpackMany against toFloat32Array, the model's input before 8bceb92
        let oldPack (encoding : Encoding) =
            [|
                for chunk in Array.chunkBySize 8 encoding do
                    (0uy, Array.indexed chunk)
                        ||> Array.fold (fun byte (i, flag) -> if flag then byte ||| (1uy <<< i) else byte)
            |]
        let packMismatches =
            encodings |> Array.Parallel.map (fun e -> Encoding.pack e <> oldPack e) |> Array.filter id |> Array.length
        printfn $"  Encoding.pack differs from the old packing in {packMismatches} of {n} encodings"
        use packedTensor = torch.tensor(packedNow, ReadOnlySpan [| int64 n; int64 Encoding.packedSize |])
        use unpacked = Encoding.unpackMany packedTensor
        let flags = unpacked.contiguous().data<float32>().ToArray()
        let old = Array.concat floats
        let inputMismatches = Seq.zip flags old |> Seq.filter (fun (a, b) -> a <> b) |> Seq.length
        printfn $"  unpackMany differs from toFloat32Array in {inputMismatches} of {old.Length} inputs (shape {unpacked.shape[0]} x {unpacked.shape[1]})"

        printfn "Repeats:"
        for _ in 1 .. 3 do
            time "encode + Encoding.pack, in parallel, concat" (fun () ->
                chunk |> Array.Parallel.map (Encoding.encode >> Encoding.pack) |> Array.concat) |> ignore
            time "encode + packInto (loop), in parallel" (fun () ->
                let buf = Array.zeroCreate<byte> (n * packedSize)
                Array.Parallel.iteri (fun i infoSet -> packInto (Encoding.encode infoSet) buf (i * packedSize)) chunk
                buf) |> ignore
            time "encode only, in parallel" (fun () -> chunk |> Array.Parallel.map Encoding.encode) |> ignore
            time "Encoding.pack only, in parallel (pre-encoded)" (fun () -> encodings |> Array.Parallel.map Encoding.pack) |> ignore
        printfn $"  server GC: {System.Runtime.GCSettings.IsServerGC}"

            // bytes allocated and time per info set, on one thread
        let allocPer name f =
            f () |> ignore    // warm up
            let a0 = GC.GetAllocatedBytesForCurrentThread()
            let sw = Stopwatch.StartNew()
            f () |> ignore
            let t = sw.Elapsed.TotalMilliseconds
            printfn $"  {name,-28} {float (GC.GetAllocatedBytesForCurrentThread() - a0) / float n,9:F0} bytes/info set  {1000.0 * t / float n,6:F2} us/info set"
        printfn "Allocation, on one thread:"
        allocPer "Encoding.encode" (fun () -> chunk |> Array.map Encoding.encode)
        allocPer "EncodeFill.encode" (fun () -> chunk |> Array.map EncodeFill.encode)
        allocPer "Encoding.pack (pre-encoded)" (fun () -> encodings |> Array.map Encoding.pack)

            // check: EncodeFill.encode against Encoding.encode, with and without game scores
        let scored =
            let rng = Random(1)
            let scores =
                Seq.initInfinite (fun _ -> GameScore.generate Rules.arena rng)
                    |> Seq.concat |> Seq.take n |> Seq.toArray
            Array.map2 (fun (i : InformationSet) s -> { i with GameScore = s }) chunk scores
        let fillMismatches =
            Array.append chunk scored
                |> Array.Parallel.map (fun i -> EncodeFill.encode i <> Encoding.encode i)
                |> Array.filter id |> Array.length
        printfn $"  EncodeFill.encode differs from Encoding.encode in {fillMismatches} of {2 * n} info sets (half with game scores)"
