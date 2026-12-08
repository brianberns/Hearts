namespace Hearts.Experiments

open System

open PlayingCards
open Hearts

/// Where a challenger gains or loses points against a champion, deal by deal, under arena rules. Each deal
/// is played five times on the same cards: with the champion in all four seats, and with the challenger
/// in each seat against three champions. The challenger's result in a seat is compared with the
/// champion's own result in that seat on the same deal: points taken, the deal-level payoff (the others'
/// average less one's own), moon shots made and suffered, the Q♠ and hearts, by pass direction. Both
/// players are deal-level, so deals stand for whole games.
module DealDiag =

    /// One seat's result in one deal.
    type private Outcome =
        {
            /// Points under the arena's moon rule (a shooter takes 0, the others 26 each).
            Points : int
            /// The others' average points less this seat's.
            Payoff : float
            /// The best (lowest) other seat's points less this seat's: what decides a 1-vs-3 game.
            VsBest : int
            ShotMoon : bool
            /// Someone else shot the moon.
            WasShot : bool
            /// Took the Q♠ (inferred: 13 or more raw points, without shooting).
            TookQueen : bool
            Hearts : int
        }

    /// Plays one deal of the given deck with the given players, and answers each seat's outcome.
    let private playDeal (players : Player[]) deck dir =
        let rules = Rules.arena
        let rec loop game =
            let infoSet = Game.currentInfoSet rules game
            let action = players[int infoSet.Player].Act infoSet
            let game = Game.addAction rules infoSet.LegalActionType action game
            match Game.tryUpdateScore rules.MoonShotScoring game with
                | Some scored ->
                    let raw = game.Deal.ClosedDeal.Score + (OpenDeal.tryFindInevitable game.Deal).Value
                    let shooterOpt = ClosedDeal.tryFindScoreShooter raw
                    Array.init Seat.numSeats (fun s ->
                        let seat = enum<Seat> s
                        let points = scored.Score[seat]
                        let others = (float (Score.sum scored.Score) - float points) / 3.0
                        let shot = shooterOpt = Some seat
                        let tookQueen = not shot && raw[seat] >= 13
                        {
                            Points = points
                            Payoff = others - float points
                            VsBest =
                                (Array.init Seat.numSeats (fun o -> if o = s then Int32.MaxValue else scored.Score[enum<Seat> o])
                                    |> Array.min) - points
                            ShotMoon = shot
                            WasShot = shooterOpt.IsSome && not shot
                            TookQueen = tookQueen
                            Hearts = if shot then 13 elif tookQueen then raw[seat] - 13 else raw[seat]
                        })
                | None -> loop game
        Game.createFirst (OpenDeal.fromDeck Seat.South dir deck) |> loop

    /// Runs the diagnostic on the given number of deals.
    let run challengerPath championPath rngSeed numDeals =
        let challengerKind, makeChallenger, challenger = Duel.load challengerPath
        use _ = challenger
        let championKind, makeChampion, champion = Duel.load championPath
        use _ = champion
        printfn $"{IO.Path.GetFileName challengerPath} ({challengerKind}) in each seat vs three {IO.Path.GetFileName championPath} ({championKind})"
        printfn $"{numDeals} deals, seed {rngSeed}, each played five times on the same cards, arena rules"
        let watch = Diagnostics.Stopwatch.StartNew()

            // per deal: its direction, and per seat the (challenger, champion) outcomes there
        let results =
            Array.Parallel.init numDeals (fun iDeal ->
                let dealSeed = SplitMixRandom.GetSeed(rngSeed, iDeal)
                let deck = Deck.shuffle (SplitMixRandom(dealSeed))
                let dir = enum<ExchangeDirection> (iDeal % ExchangeDirection.numDirections)
                let champion = makeChampion (SplitMixRandom.GetChildSeed(dealSeed, 0))
                let baseline = playDeal (Array.replicate Seat.numSeats champion) deck dir
                let pairs =
                    Array.init Seat.numSeats (fun s ->
                        let challenger = makeChallenger (SplitMixRandom.GetChildSeed(dealSeed, s + 1))
                        let players = Array.init Seat.numSeats (fun i -> if i = s then challenger else champion)
                        (playDeal players deck dir)[s], baseline[s])
                dir, pairs)

        let report name (rows : (ExchangeDirection * (Outcome * Outcome)[])[]) =
            let n = float rows.Length * float Seat.numSeats
            let mean f = rows |> Array.sumBy (fun (_, pairs) -> pairs |> Array.sumBy f) |> fun s -> s / n
                // paired difference and its standard error, deals as the independent unit
            let diff f =
                let perDeal = rows |> Array.map (fun (_, pairs) -> pairs |> Array.sumBy f |> fun s -> s / 4.0)
                let m = Array.average perDeal
                let sd = sqrt (perDeal |> Array.averageBy (fun x -> (x - m) * (x - m)))
                m, sd / sqrt (float perDeal.Length)
            let rate (b : bool) = if b then 1.0 else 0.0
            let ptsDiff, ptsSe = diff (fun (c, b) -> float (c.Points - b.Points))
            let payDiff, paySe = diff (fun (c, b) -> c.Payoff - b.Payoff)
            let bestDiff, bestSe = diff (fun (c, b) -> float (c.VsBest - b.VsBest))
            printfn "  %-8s %7.3f %7.3f %+7.3f±%.3f %+7.3f±%.3f %+7.3f±%.3f   %6.2f%% %6.2f%%  %6.2f%% %6.2f%%  %6.2f%% %6.2f%%  %5.2f %5.2f"
                name
                (mean (fun (c, _) -> float c.Points)) (mean (fun (_, b) -> float b.Points)) ptsDiff ptsSe payDiff paySe bestDiff bestSe
                (100.0 * mean (fun (c, _) -> rate c.ShotMoon)) (100.0 * mean (fun (_, b) -> rate b.ShotMoon))
                (100.0 * mean (fun (c, _) -> rate c.WasShot)) (100.0 * mean (fun (_, b) -> rate b.WasShot))
                (100.0 * mean (fun (c, _) -> rate c.TookQueen)) (100.0 * mean (fun (_, b) -> rate b.TookQueen))
                (mean (fun (c, _) -> float c.Hearts)) (mean (fun (_, b) -> float b.Hearts))

        printfn "  (challenger vs champion in the same seat on the same deal; points: lower is better; payoff and vs best: higher is better)"
        printfn "  %-8s %7s %7s %13s %13s %13s   %15s  %15s  %15s  %11s" "pass" "pts ch" "pts cp" "pts diff" "payoff diff" "vs best diff" "shot moon ch/cp" "was shot ch/cp" "took Q♠ ch/cp" "hearts ch/cp"
        report "all" results
        for dir in Enum.getValues<ExchangeDirection> do
            report (string dir) (results |> Array.filter (fun (d, _) -> d = dir))
        printfn $"  ({watch.Elapsed.TotalMinutes:F0} min)"
