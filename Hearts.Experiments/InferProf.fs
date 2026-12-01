namespace Hearts.Experiments

open System
open System.Diagnostics

open TorchSharp

open PlayingCards
open Hearts
open Hearts.Generate
open Hearts.Model

/// Checks and measures the CPU side of Hearts.Generate's batch inference on info sets from random deals,
/// without a model or GPU: whether Encoding.pack and Encoding.unpackMany give the model the same inputs as
/// Encoding.encode, whether EncodeFill.encode (a prototype) matches Encoding.encode, and the bytes
/// allocated and time per info set of each step.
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

    /// Counts the items for which the given function is true, in parallel.
    let private countWhere f items =
        items |> Array.Parallel.map f |> Array.filter id |> Array.length

    let run numDeals =

            // info sets, half of them with game scores as Hearts.Generate draws them
        let plain = infoSets numDeals
        let n = plain.Length
        let scored =
            let rng = Random(1)
            let scores =
                Seq.initInfinite (fun _ -> GameScore.generate Rules.arena rng)
                    |> Seq.concat |> Seq.take n |> Seq.toArray
            Array.map2 (fun (i : InformationSet) s -> { i with GameScore = s }) plain scores
        let all = Array.append plain scored
        printfn $"{all.Length} info sets from {numDeals} deals, half with game scores"

            // check: packing and unpacking give the model the same inputs as the encoding itself
        let encodings = all |> Array.Parallel.map Encoding.encode
        let packed = encodings |> Array.Parallel.map Encoding.pack |> Array.concat
        use packedTensor = torch.tensor(packed, ReadOnlySpan [| int64 all.Length; int64 Encoding.packedSize |])
        use unpacked = Encoding.unpackMany packedTensor
        let inputs = unpacked.contiguous().data<float32>().ToArray()
        let expected = encodings |> Array.collect Encoding.toFloat32Array
        let inputMismatches = Seq.zip inputs expected |> Seq.filter (fun (a, b) -> a <> b) |> Seq.length
        printfn $"  pack + unpackMany differ from encode in {inputMismatches} of {expected.Length} inputs"

            // check: the prototype encoder against the current one
        let fillMismatches = all |> countWhere (fun i -> EncodeFill.encode i <> Encoding.encode i)
        printfn $"  EncodeFill.encode differs from Encoding.encode in {fillMismatches} of {all.Length} info sets"

            // bytes allocated and time per info set, on one thread
        let measure name f =
            f () |> ignore    // warm up
            let a0 = GC.GetAllocatedBytesForCurrentThread()
            let sw = Stopwatch.StartNew()
            f () |> ignore
            let t = sw.Elapsed.TotalMilliseconds
            let bytes = float (GC.GetAllocatedBytesForCurrentThread() - a0) / float all.Length
            printfn $"  {name,-28} {bytes,9:F0} bytes/info set  {1000.0 * t / float all.Length,6:F2} us/info set"
        printfn "On one thread:"
        measure "Encoding.encode" (fun () -> all |> Array.map Encoding.encode)
        measure "EncodeFill.encode" (fun () -> all |> Array.map EncodeFill.encode)
        measure "Encoding.pack (pre-encoded)" (fun () -> encodings |> Array.map Encoding.pack)
