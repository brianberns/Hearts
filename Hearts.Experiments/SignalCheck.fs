/// Looks for kinds of positions in which a game-level model has learned nothing: how well its advantages match
/// the regrets of stored samples (best, ones it wasn't trained on), by distance behind the leader, phase of the
/// deal and prospects for a moon. Regrets are compared after rescaling by PayoffScale, so that they are the same
/// size at every game score.
module Hearts.Experiments.SignalCheck

open System
open System.IO
open System.Threading.Tasks

open TorchSharp
open FSharp.Core.Operators

open PlayingCards
open Hearts
open Hearts.Learn
open Hearts.Model

/// Where each part of an encoding starts (Encoding.fs).
let private directionStart = Card.numCards
let private outgoingStart = directionStart + ExchangeDirection.numDirections
let private incomingStart = outgoingStart + Card.numCards
let private playsStart = incomingStart + Card.numCards
let private trickStart = playsStart + Seat.numSeats * Card.numCards
let private voidsStart = trickStart + (Seat.numSeats - 1) * Card.numCards
let private dealScoreStart = voidsStart + (Seat.numSeats - 1) * Suit.numSuits

let private cardsByIndex = Card.allCards |> Seq.sortBy Card.toIndex |> Seq.toArray

/// What the check needs to know about a sample's position. Scores start with the player's own.
type private Position =
    {
        Legal : int[]
        IsPass : bool
        Trick : int
        GameScore : int[]
        DealScore : int[]
    }

    member this.Behind = this.GameScore[0] - Array.min this.GameScore
    member this.Own = this.DealScore[0]

    /// Number of players who have taken points in this deal.
    member this.NumTakers = this.DealScore |> Seq.where ((<) 0) |> Seq.length

    /// Has no other player taken points?
    member this.MoonPossible = not this.IsPass && this.NumTakers = (if this.Own > 0 then 1 else 0)

    /// Is the player over 100, with no moon possible, and sure to finish above someone?
    member this.IsLost =
        let totals = Array.map2 (+) this.GameScore this.DealScore
        let remaining = ClosedDeal.numPointsPerDeal - Array.sum this.DealScore
        not this.IsPass
            && Array.sum this.DealScore[1 ..] > 0
            && totals[0] >= GameScore.endThreshold
            && Array.min totals + remaining < totals[0]

/// Decodes the position in the given row of packed encodings.
let private decode (encodings : byte[]) iRow =
    let isSet k = encodings[iRow * Encoding.packedSize + k / 8] &&& (1uy <<< (k % 8)) <> 0uy
    let cards start = [| for i in 0 .. Card.numCards - 1 do if isSet (start + i) then cardsByIndex[i] |]
    let hand = cards 0
    let isHold = isSet (directionStart + int ExchangeDirection.Hold)
    let isPass = not isHold && (cards outgoingStart).Length < Pass.numCards
    let played = [| for i in 0 .. Seat.numSeats - 1 do yield! cards (playsStart + i * Card.numCards) |]
    let trick = [| for i in 0 .. Seat.numSeats - 2 do yield! cards (trickStart + i * Card.numCards) |]
    let iTrick = played.Length / Seat.numSeats
    let orElse fallback found = if Array.isEmpty found then fallback else found
    let legal =
        if isPass then hand
        elif trick.Length = 0 then
            if played |> Array.exists (fun card -> card.Suit = Suit.Hearts) then hand
            else hand |> Array.filter (fun card -> card.Suit <> Suit.Hearts) |> orElse hand
        else
            let following = hand |> Array.filter (fun card -> card.Suit = trick[0].Suit) |> orElse hand
            if iTrick = 0 then following |> Array.filter (fun card -> Card.pointValue card = 0) |> orElse following
            else following
    {
        Legal = Array.map Card.toIndex legal
        IsPass = isPass
        Trick = iTrick + 1
        GameScore = PayoffScale.readGameScores encodings iRow
        DealScore =
            let width = ClosedDeal.numPointsPerDeal
            Array.init Seat.numSeats (fun i ->
                Seq.init width (fun k -> isSet (dealScoreStart + i * width + k)) |> Seq.where id |> Seq.length)
    }

/// Regret matching, as in Strategy.
let private matchRegrets advantages =
    let best = Array.max advantages
    if best > 0.0 then
        let total = advantages |> Array.sumBy (max 0.0)
        advantages |> Array.map (fun a -> max 0.0 a / total)
    else
        let iBest = Array.IndexOf(advantages, best)
        Array.init advantages.Length (fun i -> if i = iBest then 1.0 else 0.0)

/// Kinds of position to report on.
let private groups : (string * (Position -> bool)) list =
    let playing (f : Position -> bool) (p : Position) = not p.IsPass && not p.IsLost && f p
    let range lo hi x = lo <= x && x <= hi
    [
        "all", fun _ -> true
        "lost", _.IsLost
        for lo, hi in [ 0, 0; 1, 20; 21, 40; 41, 60; 61, 80; 81, 200 ] do
            $"{lo}-{hi} behind", fun p -> not p.IsLost && range lo hi p.Behind
        "passing", _.IsPass
        for lo, hi in [ 1, 1; 2, 3; 4, 5; 6, 7; 8, 9; 10, 11; 12, 13 ] do
            $"tricks {lo}-{hi}", playing (fun p -> range lo hi p.Trick)
        "no points taken", playing (fun p -> p.NumTakers = 0)
        "own moon, 1-12 taken", playing (fun p -> p.MoonPossible && range 1 12 p.Own)
        "own moon, 13+ taken", playing (fun p -> p.MoonPossible && p.Own >= 13)
        "another's moon", playing (fun p -> p.NumTakers = 1 && p.Own = 0)
        "no moon", playing (fun p -> p.NumTakers > 1)
        "41+ behind: passing", fun p -> p.IsPass && p.Behind > 40
        "41+ behind: no points taken", playing (fun p -> p.Behind > 40 && p.NumTakers = 0)
        "41+ behind: own moon", playing (fun p -> p.Behind > 40 && p.MoonPossible && p.Own > 0)
        "41+ behind: other plays", playing (fun p -> p.Behind > 40 && not p.MoonPossible)
    ]

/// Runs the check on the stores given as a list of files and folders, separated by ";". A model trained on
/// regrets that weren't rescaled is given as "raw:<path>". Later models are compared with the first.
let run (storesArg : string) nSamples (modelArgs : string[]) =

        // read random samples
    let stores =
        storesArg.Split(';', StringSplitOptions.RemoveEmptyEntries)
            |> Array.collect (fun path ->
                if Directory.Exists path then Directory.GetFiles(path, "AdvantageSamples-Game-*.bin") |> Array.sort
                else [| path |])
            |> Array.map AdvantageSampleStore.openRead
    let encodings = Array.zeroCreate<byte> (nSamples * Encoding.packedSize)
    let regrets = Array.zeroCreate<float32> (nSamples * Model.outputSize)
    let areScaled = stores |> Array.map PayoffScale.isScaled
    let rng = Random(11)
    Array.init nSamples (fun i ->
        let store = stores[i % stores.Length]
        struct (i % stores.Length, rng.NextInt64 store.Count))
        |> Array.Parallel.iteri (fun iRow (struct (iStore, iSample)) ->
            AdvantageSampleStore.readPacked iSample encodings regrets iRow stores[iStore]
            if not areScaled[iStore] then PayoffScale.scaleRow 100f 1.0 encodings regrets iRow)
    for store in stores do store.Dispose()
    let positions = Array.Parallel.init nSamples (decode encodings)
    let factors = positions |> Array.Parallel.map (fun p -> PayoffScale.getFactor 1.0 p.GameScore)
    let targets =
        Array.Parallel.init nSamples (fun i ->
            positions[i].Legal
                |> Array.map (fun c -> float regrets[i * Model.outputSize + c]))

        // every regret should belong to a legal action
    let nStored = regrets |> Seq.where ((<>) 0f) |> Seq.length
    let nFound = targets |> Seq.sumBy (Seq.where ((<>) 0.0) >> Seq.length)
    if nFound <> nStored then failwith $"{nStored - nFound} regrets are for actions that seem illegal"

        // each model's (sum of products, sum of squares, gain over a random action) for each sample
    let results =
        modelArgs |> Array.map (fun arg ->
            let isRaw = arg.StartsWith "raw:"
            let path = if isRaw then arg.Substring 4 else arg
            let hiddenSize, hiddenLayers = let _, size, layers = Legacy.sizesOf path in size, layers
            use model = AdvantageModel.load hiddenSize hiddenLayers torch.CPU path
            let batchSize = 4_000
            let outputs = Array.zeroCreate<float32> regrets.Length
            Parallel.For(0, (nSamples + batchSize - 1) / batchSize, ParallelOptions(MaxDegreeOfParallelism = 8), fun iBatch ->
                let start = iBatch * batchSize
                let n = min batchSize (nSamples - start)
                let rows = encodings[start * Encoding.packedSize .. (start + n) * Encoding.packedSize - 1]
                use advantages = AdvantageModel.getAdvantagesPacked n rows model
                advantages.data<float32>().ToArray().CopyTo(outputs, start * Model.outputSize))
                |> ignore
            Array.Parallel.init nSamples (fun i ->
                let advantages =
                    let scale = if isRaw then factors[i] else 1.0
                    positions[i].Legal |> Array.map (fun c -> scale * float outputs[i * Model.outputSize + c])
                let dot = Array.fold2 (fun acc a b -> acc + a * b) 0.0
                struct (
                    dot advantages targets[i],
                    dot advantages advantages,
                    dot (matchRegrets advantages) targets[i] - Array.average targets[i])))

    printfn $"{nSamples} samples from {stores.Length} stores. Gain: the model's choice against a random legal one, in"
    printfn "percentage points of win chance at the start of a game (rescaled). Later models: gain less the first's."
    modelArgs |> Array.iteri (fun i arg -> printfn $"model {i + 1}: {arg}")
    let columns =
        [ for i in 1 .. modelArgs.Length do
            $"""{sprintf "corr %d" i, 8} {sprintf "gain %d" i, 15}{if i > 1 then sprintf " %15s" $"{i} - 1" else ""}""" ]
    printfn "%-28s %8s %s" "" "samples" (String.concat " " columns)
    for name, isMember in groups do
        let rows = [| for i in 0 .. nSamples - 1 do if isMember positions[i] then i |]
        if rows.Length > 1 then
            let withMargin f =
                let values = Array.map f rows
                let mean = Array.average values
                let variance = values |> Array.averageBy (fun x -> (x - mean) * (x - mean))
                sprintf "%6.3f ± %.3f" mean (1.96 * sqrt (variance / float rows.Length))
            let gain (result : struct (float * float * float)[]) i = let struct (_, _, g) = result[i] in g
            let squares = rows |> Array.sumBy (fun i -> targets[i] |> Array.sumBy (fun x -> x * x))
            let cells =
                results |> Array.mapi (fun iModel result ->
                    let products = rows |> Array.sumBy (fun i -> let struct (p, _, _) = result[i] in p)
                    let outputSquares = rows |> Array.sumBy (fun i -> let struct (_, s, _) = result[i] in s)
                    let difference =
                        if iModel = 0 then "" else sprintf " %15s" (withMargin (fun i -> gain result i - gain results[0] i))
                    sprintf "%8.3f %15s%s" (products / sqrt (squares * outputSquares)) (withMargin (gain result)) difference)
            printfn "%-28s %8d %s" name rows.Length (String.concat " " cells)
