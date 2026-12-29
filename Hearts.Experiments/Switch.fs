namespace Hearts.Experiments

open System.Diagnostics
open System.IO

open Hearts
open Hearts.Model

/// A player that switches between two models from deal to deal, according to the game score, against three
/// champions. Where the difference between two models comes from shows in how much of it a switching player
/// keeps: e.g. the better model only when far behind, or only early in the game.
module Switch =

    /// What the switch looks at: how far the player is behind the lowest score, or the highest score.
    let private getMeasure name : InformationSet -> int =
        match name with
            | "behind" -> fun infoSet -> infoSet.GameScore[infoSet.Player] - Array.min infoSet.GameScore.Points
            | "highest" -> fun infoSet -> Array.max infoSet.GameScore.Points
            | _ -> failwith $"{name}: expected behind or highest"

    /// Plays the low model while the measure is below the threshold, and the high model otherwise.
    let run measureName threshold lowPath highPath championPath rngSeed numGames =
        let getMeasure = getMeasure measureName
        let _, makeLow, low = Duel.load lowPath
        use _ = low
        let _, makeHigh, high = Duel.load highPath
        use _ = high
        let _, makeChampion, champion = Duel.load championPath
        use _ = champion
        let makeChallenger (seed : uint64) =
            let low : Player = makeLow seed
            let high : Player = makeHigh seed
            { Act = fun infoSet ->
                (if getMeasure infoSet < threshold then low else high).Act infoSet }
        printfn $"{Path.GetFileName lowPath} while {measureName} < {threshold}, else {Path.GetFileName highPath}, vs three {Path.GetFileName championPath}"
        printfn $"{numGames} games, seed {rngSeed}, duplicate deals, arena rules (0.25 is even)"
        let watch = Stopwatch.StartNew()
        let rate = Tournament.runSeeded rngSeed numGames makeChampion makeChallenger
        let margin = 1.96 * sqrt (float rate * (1.0 - float rate) / float numGames)
        printfn $"challenger win rate: %.4f{rate} ± %.4f{margin}   (%.0f{watch.Elapsed.TotalMinutes} min)"
