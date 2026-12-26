namespace Hearts.Experiments

open System
open System.Diagnostics
open System.IO

open Hearts
open Hearts.Heuristic
open Hearts.Model

/// Two models head to head, by game wins under arena rules: the challenger against three copies of the
/// champion, with duplicate deals. Either may be the production model, in the encoding before ad5bebe
/// (see Legacy), so this compares models that differ in encoding as HeartsArenaBot's duel.py does, but
/// in the F# engine.
module Duel =

    /// Loads the model in the given checkpoint, in whichever encoding it was trained on, or Killer
    /// Hearts V8 for "killer". Answers a description, a seeded player factory, and what to dispose of.
    let load path =
        if String.Equals(path, "killer", StringComparison.OrdinalIgnoreCase) then
            "Killer Hearts V8", (fun (_ : uint64) -> Killer.player), { new IDisposable with member _.Dispose() = () }
        else
        let inputSize, hiddenSize, numHiddenLayers = Legacy.sizesOf path
        if inputSize = Legacy.inputSize then
            let model = Legacy.load path
            "540-flag encoding", Legacy.createPlayerSeeded model, (model :> IDisposable)
        elif inputSize = Model.inputSize then
            let model = AdvantageModel.load hiddenSize numHiddenLayers TorchSharp.torch.CPU path
            if model.IsGameLevel then
                "game-level", Strategy.createPlayerSeeded model, (model :> IDisposable)
            else
                "deal-level", Strategy.createPlayerSeeded model, (model :> IDisposable)
        else failwith $"{path}: unknown encoding ({inputSize} inputs)"

    /// Runs the duel on the deals of the given seed.
    let run challengerPath championPath rngSeed numGames =
        let challengerKind, makeChallenger, challenger = load challengerPath
        use _ = challenger
        let championKind, makeChampion, champion = load championPath
        use _ = champion
        printfn $"{Path.GetFileName challengerPath} ({challengerKind}) vs three {Path.GetFileName championPath} ({championKind})"
        printfn $"{numGames} games, seed {rngSeed}, duplicate deals, arena rules (0.25 is even)"
        let watch = Stopwatch.StartNew()
        let rate = Tournament.runSeeded rngSeed numGames makeChampion makeChallenger
        let margin = 1.96 * sqrt (float rate * (1.0 - float rate) / float numGames)
        printfn $"challenger win rate: %.4f{rate} ± %.4f{margin}   (%.0f{watch.Elapsed.TotalMinutes} min)"
