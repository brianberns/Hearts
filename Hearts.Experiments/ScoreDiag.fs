namespace Hearts.Experiments

open System

open PlayingCards
open Hearts

/// How a game-level player responds to the game score, under arena rules. The player (the actor) sits in
/// one seat against three champions; a deal-level champion ignores the game score, so any change in how the
/// deal goes is the actor's doing. Each deal is played once at 0-0-0-0 and once at each scenario's score,
/// on the same cards with the same random numbers, and each seat's result is compared with its own at
/// 0-0-0-0. The seats' roles rotate from deal to deal, so no seat or pass direction is favoured.
module ScoreDiag =

    /// A game score, by role: the actor, the high scorer, and two others.
    type private Scenario =
        {
            Name : string
            Description : string
            /// Start points of the actor, the high scorer, the third role and the fourth.
            Points : int[]
            RoleNames : string[]
        }

    let private scenarios =
        [|
            {
                Name = "lead"
                Description = "the actor leads at 30 and the high scorer at 90 can end the game: feed the high scorer?"
                Points = [| 30; 90; 60; 60 |]
                RoleNames = [| "actor 30"; "high 90"; "mid 60"; "mid 60" |]
            }
            {
                Name = "trail"
                Description = "the actor trails at 70 behind a low scorer at 30, and the high scorer at 90 can end the game: spare the high scorer, feed the low?"
                Points = [| 70; 90; 30; 60 |]
                RoleNames = [| "actor 70"; "high 90"; "low 30"; "other 60" |]
            }
            {
                Name = "trail98"
                Description = "as trail, but the high scorer at 98 ends the game with any point: protect the high scorer at any cost?"
                Points = [| 75; 98; 30; 60 |]
                RoleNames = [| "actor 75"; "high 98"; "low 30"; "other 60" |]
            }
        |]

    /// One role's result in one deal.
    type private Outcome =
        {
            /// Points taken in this deal, under the arena's moon rule.
            Points : int
            ShotMoon : bool
            /// Took the Q♠ (inferred: 13 or more raw points, without shooting).
            TookQueen : bool
            Hearts : int
            /// The actor played the Q♠ on a trick this role won.
            GotActorsQueen : bool
        }

    /// Plays one deal of the given deck from the given score, and answers each seat's outcome.
    let private playDeal (players : Player[]) deck dir (start : int[]) =
        let rules = Rules.arena
        let rec loop game =
            let infoSet = Game.currentInfoSet rules game
            let action = players[int infoSet.Player].Act infoSet
            let game = Game.addAction rules infoSet.LegalActionType action game
            match Game.tryUpdateScore rules.MoonShotScoring game with
                | Some scored ->
                    let raw = game.Deal.ClosedDeal.Score + (OpenDeal.tryFindInevitable game.Deal).Value
                    let shooterOpt = ClosedDeal.tryFindScoreShooter raw
                        // who played the Q♠ and who won it, if its trick was played out
                    let queenOpt =
                        game.Deal.ClosedDeal.CompletedTricks
                            |> Seq.tryPick (fun trick ->
                                trick
                                    |> Trick.plays
                                    |> Seq.tryFind (fun (_, card) -> card = Card.queenOfSpades)
                                    |> Option.map (fun (player, _) -> player, (Trick.highPlayerOpt trick).Value))
                    Array.init Seat.numSeats (fun s ->
                        let seat = enum<Seat> s
                        let shot = shooterOpt = Some seat
                        let tookQueen = not shot && raw[seat] >= 13
                        {|
                            Points = scored.Score[seat] - start[s]
                            ShotMoon = shot
                            TookQueen = tookQueen
                            Hearts = if shot then 13 elif tookQueen then raw[seat] - 13 else raw[seat]
                            QueenFrom = queenOpt |> Option.filter (fun (_, winner) -> winner = seat) |> Option.map fst
                        |})
                | None -> loop game
        let deal = OpenDeal.fromDeck Seat.South dir deck
        Game.create deal (Score.ofPoints start) |> loop

    /// Runs the diagnostic on the given number of deals.
    let run actorPath championPath rngSeed numDeals =
        let actorKind, makeActor, actor = Duel.load actorPath
        use _ = actor
        let championKind, makeChampion, champion = Duel.load championPath
        use _ = champion
        printfn $"{IO.Path.GetFileName actorPath} ({actorKind}) in one seat vs three {IO.Path.GetFileName championPath} ({championKind})"
        printfn $"{numDeals} deals, seed {rngSeed}, each played at 0-0-0-0 and at each scenario's score on the same cards, arena rules"
        let watch = Diagnostics.Stopwatch.StartNew()

            // per deal and scenario: per role, (outcome at the scenario's score, outcome at 0-0-0-0)
        let results =
            Array.Parallel.init numDeals (fun iDeal ->
                let dealSeed = SplitMixRandom.GetSeed(rngSeed, iDeal)
                let deck = Deck.shuffle (SplitMixRandom(dealSeed))
                let dir = enum<ExchangeDirection> (iDeal % ExchangeDirection.numDirections)
                    // seat of each role: the actor, then the other roles in a rotating order
                let actorSeat = (iDeal / ExchangeDirection.numDirections) % Seat.numSeats
                let shift = (iDeal / (ExchangeDirection.numDirections * Seat.numSeats)) % 3
                let roleSeats =
                    Array.append [| actorSeat |] (Array.init 3 (fun r -> (actorSeat + 1 + (r + shift) % 3) % Seat.numSeats))
                let play (points : int[]) =
                    let start = Array.zeroCreate Seat.numSeats
                    for r in 0 .. 3 do start[roleSeats[r]] <- points[r]
                        // fresh players with the same seeds in every play, so only the score differs
                    let actor = makeActor (SplitMixRandom.GetChildSeed(dealSeed, 1))
                    let champion = makeChampion (SplitMixRandom.GetChildSeed(dealSeed, 0))
                    let players = Array.init Seat.numSeats (fun s -> if s = actorSeat then actor else champion)
                    let outcomes = playDeal players deck dir start
                    Array.init 4 (fun r ->
                        let o = outcomes[roleSeats[r]]
                        {
                            Points = o.Points
                            ShotMoon = o.ShotMoon
                            TookQueen = o.TookQueen
                            Hearts = o.Hearts
                            GotActorsQueen = r <> 0 && o.QueenFrom = Some (enum<Seat> actorSeat)
                        })
                let baseline = play [| 0; 0; 0; 0 |]
                scenarios |> Array.map (fun sc -> play sc.Points, baseline))

        let rate (b : bool) = if b then 1.0 else 0.0
        for iSc in 0 .. scenarios.Length - 1 do
            let sc = scenarios[iSc]
            printfn ""
            printfn $"{sc.Name}: {sc.Description}"
            printfn "  (each role at this score vs the same seat at 0-0-0-0 on the same deal; ± one standard error)"
            printfn "  %-9s %7s %7s %14s   %14s  %14s  %16s  %16s" "role" "pts" "pts 0" "pts diff" "Q♠ / Q♠ 0" "hearts / 0" "got actor's Q♠" "shot moon / 0"
            for r in 0 .. 3 do
                let pairs = results |> Array.map (fun perSc -> let sco, b = perSc[iSc] in sco[r], b[r])
                let n = float pairs.Length
                let mean f = (pairs |> Array.sumBy f) / n
                let diff f =
                    let xs = pairs |> Array.map f
                    let m = Array.average xs
                    let sd = sqrt (xs |> Array.averageBy (fun x -> (x - m) * (x - m)))
                    m, sd / sqrt n
                let ptsDiff, ptsSe = diff (fun (s, b) -> float (s.Points - b.Points))
                let qDiff, qSe = diff (fun (s, b) -> rate s.TookQueen - rate b.TookQueen)
                let gDiff, gSe = diff (fun (s, b) -> rate s.GotActorsQueen - rate b.GotActorsQueen)
                printfn "  %-9s %7.3f %7.3f %+7.3f±%.3f   %5.2f%% %5.2f%%  %5.2f %5.2f    %5.2f%% %+5.2f±%.2f  %5.2f%% %5.2f%%   (Q♠ diff %+5.2f±%.2f)"
                    sc.RoleNames[r]
                    (mean (fun (s, _) -> float s.Points)) (mean (fun (_, b) -> float b.Points)) ptsDiff ptsSe
                    (100.0 * mean (fun (s, _) -> rate s.TookQueen)) (100.0 * mean (fun (_, b) -> rate b.TookQueen))
                    (mean (fun (s, _) -> float s.Hearts)) (mean (fun (_, b) -> float b.Hearts))
                    (100.0 * mean (fun (s, _) -> rate s.GotActorsQueen)) (100.0 * gDiff) (100.0 * gSe)
                    (100.0 * mean (fun (s, _) -> rate s.ShotMoon)) (100.0 * mean (fun (_, b) -> rate b.ShotMoon))
                    (100.0 * qDiff) (100.0 * qSe)
        printfn ""
        printfn $"  ({watch.Elapsed.TotalMinutes:F0} min)"
