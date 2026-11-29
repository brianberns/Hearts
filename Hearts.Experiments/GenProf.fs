namespace Hearts.Experiments

open System
open System.Diagnostics
open System.IO

open Hearts
open Hearts.Generate
open Hearts.Learn
open Hearts.Model

/// Counts and times the work in one of Hearts.Generate's deal batches: a copy of Inference.complete
/// with stopwatches, driving Traverse.traverse with uniform random strategies (the tree's shape does
/// not depend on the strategies), so it needs no model or GPU. The count of info sets that need a
/// strategy, times InferProf's cost per info set, estimates the serial inference work a batch adds.
module GenProf =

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

    let private map2 f a b = Array.zip a b |> Array.Parallel.map (fun (x, y) -> f x y)

    let private getComp = function
        | Complete comp -> comp
        | _ -> failwith "Unexpected"

    let run numDeals =
        let settings =
            { Settings.create false Unchecked.defaultof<_> with DealBatchSize = numDeals }
        let path = Path.Combine(Path.GetTempPath(), $"genprof-{Guid.NewGuid()}.bin")
        use state = AdvantageState.create None (AdvantageSampleStore.create 2 path)

        let swBook = Stopwatch()       // gathering and replacing nodes (serial)
        let swStrat = Stopwatch()      // strategies (here random; with a model, batch inference)
        let swCont = Stopwatch()       // continuations (parallel)
        let mutable nInfoSets = 0L
        let mutable maxDepth = 0

        let rec loop depth (nodeArrays : Node[][]) =
            if Array.isEmpty nodeArrays then Array.empty
            else
                maxDepth <- max maxDepth depth
                swBook.Start()
                let infoSets, conts =
                    nodeArrays |> Seq.concat
                        |> Seq.choose (function
                            | GetStrategy gs -> Some (gs.InformationSet, gs.Continuation)
                            | _ -> None)
                        |> Seq.toArray |> Array.unzip
                swBook.Stop()
                nInfoSets <- nInfoSets + int64 infoSets.Length
                swStrat.Start()
                let strategies = infoSets |> Array.map (fun i -> Strategy.random i.LegalActions.Length)
                swStrat.Stop()
                swCont.Start()
                let batch = map2 (|>) strategies conts
                swCont.Stop()
                swBook.Start()
                let nonInitial = (nodeArrays, batch) ||> replace (function GetStrategy _ -> None | n -> Some n)
                let childArrays, conts =
                    nonInitial |> Seq.concat
                        |> Seq.choose (function
                            | GetUtility gu -> Some (gu.Children, gu.Continuation)
                            | _ -> None)
                        |> Seq.toArray |> Array.unzip
                swBook.Stop()
                let comps = loop (depth + 1) childArrays |> Array.map (Array.map getComp)
                swCont.Start()
                let done' = map2 (|>) comps conts
                swCont.Stop()
                swBook.Start()
                let result = (nonInitial, done') ||> replace (function GetUtility _ -> None | n -> Some n)
                swBook.Stop()
                result

        let rng = Random(0)
        let games =
            Seq.initInfinite (fun _ -> GameScore.generate settings.Rules rng)
                |> Seq.collect (Seq.mapi (fun iDeal score ->
                    let dealer = enum<Seat> (iDeal % Seat.numSeats)
                    let dir = enum<ExchangeDirection> (iDeal % ExchangeDirection.numDirections)
                    Game.create (OpenDeal.fromDeck dealer dir (PlayingCards.Deck.shuffle rng)) score))
                |> Seq.take numDeals |> Seq.toArray

        let sw = Stopwatch.StartNew()
        let swTrav = Stopwatch.StartNew()
        let roots = games |> Array.Parallel.map (Traverse.traverse settings state (Random(1)))
        swTrav.Stop()
        let samples =
            loop 0 [| roots |] |> Array.exactlyOne |> Array.collect (getComp >> _.Samples)
        sw.Stop()

        printfn $"{numDeals} deals: {samples.Length} samples ({samples.Length / numDeals} per deal), {nInfoSets} info sets needing a strategy ({nInfoSets / int64 numDeals} per deal), depth {maxDepth}"
        printfn $"  total {sw.Elapsed.TotalSeconds:F1} s: roots {swTrav.Elapsed.TotalSeconds:F1}, bookkeeping (serial) {swBook.Elapsed.TotalSeconds:F1}, random strategies {swStrat.Elapsed.TotalSeconds:F1}, continuations (parallel) {swCont.Elapsed.TotalSeconds:F1}"
        let perInfoSet = 1.34 / 50_000.0   // InferProf: serial CPU work per info set in getFromAdvantage today
        printfn $"  estimated serial inference work with a model: {float nInfoSets * perInfoSet:F1} s"
        state.Dispose()
        File.Delete(path)
