namespace Hearts.Experiments

open System

open PlayingCards
open Hearts

/// Each seat's chance of winning a game from the given game score, by playing whole games from it with
/// the given model in every seat, under arena rules: an empirical W, without a fitted formula. The
/// dealer and the first deal's pass direction rotate from game to game, so no seat is favoured.
module FromScore =

    /// Plays one deal to its end, and answers the game with its score updated.
    let rec private playDeal rules (player : Player) game =
        let infoSet = Game.currentInfoSet rules game
        let action = player.Act infoSet
        let game = Game.addAction rules infoSet.LegalActionType action game
        match Game.tryUpdateScore rules.MoonShotScoring game with
            | Some game -> game
            | None -> playDeal rules player game

    /// Plays a game from the given score to its end, and answers its winners.
    let private playGame (player : Player) (rng : Random) startScore dealer dir =
        let rules = Rules.arena
        let rec loop (score : Score) dealer dir =
            let deal = OpenDeal.fromDeck dealer dir (Deck.shuffle rng)
            let game = playDeal rules player (Game.create deal score)
            if GameScore.isOver rules.TieGame game.Score then
                GameScore.findGameWinners rules.TieGame game.Score
            else loop game.Score (Seat.incr 1 dealer) (ExchangeDirection.next dir)
        loop (Score.ofPoints startScore) dealer dir

    /// Runs the given number of games from the given score.
    let run modelPath rngSeed numGames (startScore : int[]) =
        let kind, makePlayer, model = Duel.load modelPath
        use _ = model
        printfn $"{IO.Path.GetFileName modelPath} ({kind}) in every seat, from %A{startScore}, {numGames} games, seed {rngSeed}, arena rules"
        let watch = Diagnostics.Stopwatch.StartNew()
        let wins =
            Array.Parallel.init numGames (fun iGame ->
                let seed = SplitMixRandom.GetSeed(rngSeed, iGame)
                let player = makePlayer (SplitMixRandom.GetChildSeed(seed, 0))
                let rng = SplitMixRandom(seed)
                let dealer = enum<Seat> (iGame % Seat.numSeats)
                let dir = enum<ExchangeDirection> ((iGame / Seat.numSeats) % ExchangeDirection.numDirections)
                let winners = playGame player rng startScore dealer dir
                Array.init Seat.numSeats (fun s -> if winners.Contains(enum<Seat> s) then 1 else 0))
            |> Array.reduce (Array.map2 (+))
        let n = float numGames
        let rate w = float w / n
        let margin p k = 1.96 * sqrt (p * (1.0 - p) / (n * float k))
        for s in 0 .. Seat.numSeats - 1 do
            let p = rate wins[s]
            printfn $"  seat {s} (start {startScore[s]}): wins %.4f{p} ± %.4f{margin p 1}"
            // seats that start level share a chance of winning: pool them
        for points in Array.distinct startScore do
            let seats = [| for s in 0 .. Seat.numSeats - 1 do if startScore[s] = points then s |]
            if seats.Length > 1 then
                let p = (seats |> Array.sumBy (fun s -> rate wins[s])) / float seats.Length
                printfn $"  the {seats.Length} seats at {points}, pooled: each wins %.4f{p} ± %.4f{margin p seats.Length}"
        printfn $"  ({watch.Elapsed.TotalMinutes:F0} min)"
