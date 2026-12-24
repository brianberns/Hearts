namespace Hearts.Experiments

open System
open System.Diagnostics
open System.IO

open MathNet.Numerics.LinearAlgebra

open PlayingCards
open Hearts
open Hearts.Heuristic
open Hearts.Model

/// How should a player choose from the model's strategy? Strategy's player samples it. This compares
/// that with less random ways, for passes and plays separately.
///
/// A variation is "<rule>" for both, or "<pass rule>/<play rule>". The rules:
///    sample     sample the strategy, as Strategy's player does
///    power=<k>  sample in proportion to each probability to the power k (higher is less random)
///    cut=<p>    sample, but never an action less likely than p (unless it's the most likely)
///    argmax     the most likely card
///    class      the most likely class of equivalent cards, by total probability, and its lowest card:
///               the deterministic player of a4830da, removed in 2463804
///    classmean  the same, but by average probability, so a class counts once however many cards it has
///    classmix   the same class as classmean, but a card sampled from it by probability
///    samplemean sample a class by average probability, then a card within it by probability
module Sharpen =

    /// Groups legal plays into classes of equivalent cards: same suit, with every card ranked between
    /// them worth the same points, not possibly in an opponent's hand and not winning the current trick
    /// (the last was missed by a4830da's player, which took a card that ducks and one that wins for equals).
    /// Answers each class's indexes among the legal actions, lowest card first. When passing, each card is
    /// its own class.
    let private classes (infoSet : InformationSet) =
        let isOutstanding card =
            infoSet.Deal.UnplayedCards.Contains(card)
                && not (infoSet.Hand.Contains(card))
        let winningCardOpt =
            infoSet.Deal.CurrentTrickOpt
                |> Option.bind _.HighPlayOpt
                |> Option.map snd
        let isRun (low : Card) (high : Card) =
            [ int low.Rank .. int high.Rank ]
                |> Seq.forall (fun r ->
                    let card = Card(enum<Rank> r, low.Suit)
                    Card.pointValue card = Card.pointValue low
                        && not (isOutstanding card)
                        && Some card <> winningCardOpt)
        let sorted =
            infoSet.LegalActions
                |> Array.indexed
                |> Array.sortBy (fun (_, card) -> card.Suit, card.Rank)
        match infoSet.LegalActionType with
            | ActionType.Pass -> sorted |> Array.map (fst >> List.singleton)
            | ActionType.Play ->
                Array.foldBack (fun (i, card : Card) classes ->
                    match classes with
                        | ((_, lowest : Card) :: _ as cls) :: rest
                            when card.Suit = lowest.Suit && isRun card lowest ->
                            ((i, card) :: cls) :: rest
                        | _ -> [ i, card ] :: classes) sorted []
                    |> List.map (List.map fst)
                    |> List.toArray

    /// Parses a rule: a function from an info set and its strategy to the index of the chosen action.
    let private parseRule (text : string) =
        let sample (rng : Random) weights =
            let v = DenseVector.ofArray weights
            Vector.sample rng (v / Vector.sum v)
        match text.Split('=') with
            | [| "sample" |] ->
                fun rng _ (strategy : Vector<float32>) -> Vector.sample rng strategy
            | [| "power"; k |] ->
                let k = float32 k
                fun rng _ strategy ->
                    let top = Vector.max strategy   // avoid underflow
                    strategy.ToArray() |> Array.map (fun p -> (p / top) ** k) |> sample rng
            | [| "cut"; least |] ->
                let least = float32 least
                fun rng _ strategy ->
                    let least = min least (Vector.max strategy)
                    strategy.ToArray() |> Array.map (fun p -> if p >= least then p else 0.0f) |> sample rng
            | [| "argmax" |] ->
                fun _ _ strategy -> Vector.maxIndex strategy
            | [| "class" |] ->
                fun _ infoSet strategy ->
                    classes infoSet
                        |> Array.maxBy (List.sumBy (fun i -> strategy[i]))
                        |> List.head
            | [| "classmean" |] ->
                fun _ infoSet strategy ->
                    classes infoSet
                        |> Array.maxBy (List.averageBy (fun i -> strategy[i]))
                        |> List.head
            | [| "classmix" |] ->
                fun rng infoSet strategy ->
                    let best =
                        classes infoSet
                            |> Array.maxBy (List.averageBy (fun i -> strategy[i]))
                    strategy.ToArray()
                        |> Array.mapi (fun i p -> if List.contains i best then p else 0.0f)
                        |> sample rng
            | [| "samplemean" |] ->
                fun rng infoSet strategy ->
                    let weights = strategy.ToArray()
                    for cls in classes infoSet do
                        for i in cls do
                            weights[i] <- weights[i] / float32 cls.Length   // a class's weights now add up to its average
                    sample rng weights
            | _ -> failwith $"unknown rule: {text}"

    /// Creates a player of the given variation.
    let private createPlayer model (variation : string) =
        let passRule, playRule =
            match variation.Split('/') with
                | [| rule |] -> parseRule rule, parseRule rule
                | [| pass; play |] -> parseRule pass, parseRule play
                | _ -> failwith $"unknown variation: {variation}"
        fun seed ->
            let rng = SplitMixRandom(seed) :> Random
            let act (infoSet : InformationSet) =
                let strategy = Strategy.getFromAdvantage model [| infoSet |] |> Array.exactlyOne
                let rule =
                    match infoSet.LegalActionType with
                        | ActionType.Pass -> passRule
                        | ActionType.Play -> playRule
                infoSet.LegalActions[rule rng infoSet strategy]
            { Act = act }

    let private defaults =
        [| "sample"; "argmax"; "class"; "argmax/sample"; "sample/argmax"; "power=2"; "power=4"; "cut=0.1" |]

    /// Plays each variation of the challenger against three champions, on the same deals.
    let run challengerPath championPath rngSeed numGames variations =
        let variations = if Array.isEmpty variations then defaults else variations
        let _, hiddenSize, numHiddenLayers = Legacy.sizesOf challengerPath
        use model = AdvantageModel.load hiddenSize numHiddenLayers TorchSharp.torch.CPU challengerPath
        let kind, makeChampion, champion = Duel.load championPath
        use _ = champion
        let players = variations |> Array.map (fun v -> v, createPlayer model v)   // reject typos now
        printfn $"{Path.GetFileName challengerPath} vs three {Path.GetFileName championPath} ({kind})"
        printfn $"{numGames} games each, seed {rngSeed}, duplicate deals, arena rules (0.25 is even)"
        for name, makePlayer in players do
            let watch = Stopwatch.StartNew()
            let rate = Tournament.runSeeded rngSeed numGames makeChampion makePlayer |> float
            let margin = 1.96 * sqrt (rate * (1.0 - rate) / float numGames)
            printfn $"%-16s{name} %.4f{rate} ± %.4f{margin}   (%.1f{watch.Elapsed.TotalMinutes} min)"
