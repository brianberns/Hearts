namespace Hearts.Experiments

open System

open Hearts
open Hearts.Generate

/// Tabulates how much win chance a point of deal-level payoff is worth at each stage of the game, to
/// choose λ for a blended payoff u = ΔW + λ·d (ΔW: Hearts.Generate's game-level payoff; d: its
/// deal-level payoff, in points). For a game score s, every next-deal outcome of GameScore's deal
/// model gives each seat a ΔW and a d; c(s), the slope of ΔW on d through the origin, is the win
/// chance a point is worth there. States are the starting scores of deals in games that GameScore
/// generates, so they count as often as games reach them.
module Lambda =

    /// Per-state statistics, pooled over the seats: Σ p·ΔW·d, Σ p·d², Σ p·ΔW².
    let private stateStats rules (score : Score) =
        let before = WinChance.getWinChances rules score
        let mutable sumWD = 0.0
        let mutable sumDD = 0.0
        let mutable sumWW = 0.0
        for (dealPoints : int[], prob) in GameScore.dealOutcomes do
            let after =
                WinChance.getWinChances rules (score + Score.ofPoints dealPoints)
            let d = DealScore.getPayoff (Score.ofPoints dealPoints)
            for i in 0 .. Seat.numSeats - 1 do
                let dw = float (after[i] - before[i])
                let dd = float d[i]
                sumWD <- sumWD + prob * dw * dd
                sumDD <- sumDD + prob * dd * dd
                sumWW <- sumWW + prob * dw * dw
        sumWD, sumDD, sumWW

    let run seed numGames =
        let rules = Rules.arena
        let rng = Random(seed : int)
        let states =
            Array.init numGames (fun _ ->
                GameScore.generate rules rng |> Seq.toArray)
                |> Array.concat
        printfn $"{states.Length} deal starts from {numGames} games"

        let stats =
            states
                |> Array.Parallel.map (fun score ->
                    let leader = Array.max score.Points
                    leader, stateStats rules score)

            // pool by leader score, in bins of 10
        let bins =
            stats
                |> Array.groupBy (fun (leader, _) -> min 9 (leader / 10))
                |> Array.sortBy fst
                |> Array.map (fun (bin, group) ->
                    let wd = group |> Array.sumBy (fun (_, (x, _, _)) -> x)
                    let dd = group |> Array.sumBy (fun (_, (_, x, _)) -> x)
                    let ww = group |> Array.sumBy (fun (_, (_, _, x)) -> x)
                    bin, group.Length, wd / dd, sqrt (ww / dd))

        printfn ""
        printfn "  leader  share    c = slope   RMS ΔW / RMS d   (win chance per point)"
        for (bin, n, slope, ratio) in bins do
            let label = $"{bin * 10}-{bin * 10 + 9}"
            printfn $"  {label,6}  {float n / float states.Length,5:P1}  {slope,10:F5}  {ratio,15:F5}"

            // deal term's share of the payoff's variance, by bin, for λ = c of each bin
        printfn ""
        printfn "  deal term's share of payoff variance, λ²·Σd² / (λ²·Σd² + ΣΔW²), for λ = c at:"
        let header =
            bins |> Array.map (fun (bin, _, _, _) -> $"{bin * 10,6}") |> String.concat ""
        printfn $"  leader{header}"
        for (lbin, _, lambda, _) in bins do
            let row =
                bins
                    |> Array.map (fun (_, _, _, ratio) ->
                        let share = lambda * lambda / (lambda * lambda + ratio * ratio)
                        $"{share,6:P0}")
                    |> String.concat ""
            printfn $"  λ={lbin * 10,-3} {row}"
