namespace Hearts.Experiments

open System
open System.Diagnostics
open System.Threading

open TorchSharp

open PlayingCards
open Hearts
open Hearts.Generate
open Hearts.Model

/// Calls the model on single info sets from many threads at once, as a tournament does, to reproduce
/// native memory corruption quickly. Each variant leaves out or changes one step of Strategy's inference.
module Stress =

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

    /// Copies the given advantages to the CPU, as Strategy does.
    let private getData (advantages : torch.Tensor) =
        use advantages = advantages.``to``(torch.CPU, disposeAfter = true)
        use accessor = advantages.data<float32>()
        accessor.ToArray()

    /// One inference of the given info set by the given variant.
    let private infer variant (model : AdvantageModel) (infoSet : InformationSet) : float32[] =
        match variant with
            | "full" ->   // exactly as a tournament player does
                Strategy.getFromAdvantage model [| infoSet |] |> ignore
                Array.empty
            | "nogamelevel" ->   // as full, without reading the IsGameLevel buffer
                let packed = AdvantageModel.pack false [| infoSet |]
                Strategy.getAdvantageData 1 packed model
            | "float" ->   // no packing or unpacking: a float tensor from a copied array
                use _ = torch.no_grad()
                use _ = torch.NewDisposeScope()   // keeps the model's intermediate tensors alive (TorchSharp #1583)
                let floats = infoSet |> Encoding.encode |> Encoding.toFloat32Array
                use input = torch.tensor(floats, ReadOnlySpan [| 1L; int64 Encoding.encodedLength |])
                use advantages = input --> model
                getData advantages
            | "unpack" ->   // only packing and unpacking, no model
                use _ = torch.no_grad()
                let packed = AdvantageModel.pack false [| infoSet |]
                use packedInput = torch.tensor(packed, ReadOnlySpan [| 1L; int64 Encoding.packedSize |])
                use input = Encoding.unpackMany packedInput
                getData input
            | _ -> failwith $"unknown variant {variant}"

    let run modelPath seconds numThreads variant =
        let model = Players.loadModel modelPath
        let infoSets = infoSets 200
        printfn $"{variant}: {numThreads} threads for {seconds} s, {infoSets.Length} info sets, {torch.get_num_threads ()} torch threads"
        let stopwatch = Stopwatch.StartNew()
        let mutable count = 0L
        let threads =
            [| for iThread in 0 .. numThreads - 1 ->
                Thread((fun () ->
                    let mutable i = iThread
                    while stopwatch.Elapsed.TotalSeconds < float seconds do
                        infer variant model infoSets[i % infoSets.Length] |> ignore
                        Interlocked.Increment(&count) |> ignore
                        i <- i + numThreads), IsBackground = true) |]
        for thread in threads do thread.Start()
        while threads |> Array.exists _.IsAlive do
            Thread.Sleep(10_000)
            printfn $"  {stopwatch.Elapsed.TotalSeconds,5:F0} s: {Interlocked.Read(&count)} inferences, {Process.GetCurrentProcess().Threads.Count} threads"
        printfn $"done: {count} inferences, {float count / stopwatch.Elapsed.TotalSeconds:F0}/s"
