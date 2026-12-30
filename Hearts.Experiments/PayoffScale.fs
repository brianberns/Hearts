namespace Hearts.Experiments

open System
open System.Collections.Concurrent

open Hearts
open Hearts.Model
open Hearts.Generate
open Hearts.Learn

/// How much a seat's chance of winning the game (WinChance) typically changes over one deal, given the game
/// score. A game-level payoff divided by it is the same size at every score, so a trailing player's choices
/// don't vanish into the network's error. The game score and the player are fixed for a whole deal, so every
/// regret at an information set is divided by the same number, which leaves regret matching unchanged.
module PayoffScale =

    let private rules = Rules.arena

    /// Chances of winning, by sorted game score.
    let private winChances = ConcurrentDictionary<struct (int * int * int * int), float32[]>()

    let private getWinChances (sorted : int[]) =
        winChances.GetOrAdd(
            struct (sorted[0], sorted[1], sorted[2], sorted[3]),
            fun _ -> WinChance.getWinChances rules (Score.ofPoints sorted))

    /// Root mean square change over the next deal in each seat's chance of winning, by sorted game score.
    /// GameScore's model of a deal treats the seats alike, so their order doesn't matter.
    let private typicalChanges = ConcurrentDictionary<struct (int * int * int * int), float[]>()

    let private getTypicalChanges (sorted : int[]) =
        typicalChanges.GetOrAdd(
            struct (sorted[0], sorted[1], sorted[2], sorted[3]),
            fun _ ->
                let before = getWinChances sorted
                let sums = Array.zeroCreate Seat.numSeats   // use mutation for speed
                for dealPoints, prob in GameScore.dealOutcomes do
                    let after = Array.map2 (+) sorted dealPoints
                    let seats = Array.init Seat.numSeats id
                    Array.Sort(after, seats)
                    let chances = getWinChances after
                    for i in 0 .. Seat.numSeats - 1 do
                        let change = float chances[i] - float before[seats[i]]
                        sums[seats[i]] <- sums[seats[i]] + float prob * change * change
                Array.map sqrt sums)

    /// Smallest typical change to divide by: below it, float32's rounding of the chances would show.
    let private minChange = 1e-6

    /// Typical change for the first of the given seats' game scores.
    let getTypicalChange (points : int[]) =
        let sorted = Array.sort points
        let changes = getTypicalChanges sorted
        max minChange changes[Array.IndexOf(sorted, points[0])]

    /// Typical change at the start of a game.
    let private initialChange = lazy getTypicalChange (Array.zeroCreate Seat.numSeats)

    /// What to multiply a game-level regret by, given the game scores from the player's point of view. Regrets
    /// at 0-0-0-0 are unchanged. A power of 1 evens out the payoffs completely; 0 leaves them alone.
    let getFactor power points =
        (initialChange.Value / getTypicalChange points) ** power

    let private gameScoreStart = Encoding.encodedLength - Seat.numSeats * Encoding.gameScoreCap

    /// Reads the game scores, starting with the player's own, from a packed encoding in the given row.
    let readGameScores (encodings : byte[]) iRow =
        let start = iRow * Encoding.packedSize
        Array.init Seat.numSeats (fun iSeat ->
            let first = gameScoreStart + iSeat * Encoding.gameScoreCap
            let mutable n = 0
            for k in first .. first + Encoding.gameScoreCap - 1 do
                if encodings[start + k / 8] &&& (1uy <<< (k % 8)) <> 0uy then n <- n + 1
            n)

    /// Are the given store's regrets already in the trainer's units? Hearts.Generate has scaled game-level
    /// payoffs since 2026-12-29, and deal-level regrets are in points. Older game-level stores hold changes in a
    /// chance of winning, which can't exceed 2. (The store's header doesn't say which it is. A generator with a
    /// very small absolute scale would be mistaken for an old one.)
    let isScaled (store : AdvantageSampleStore) =
        let n = int (min 2000L store.Count)
        let encodings = Array.zeroCreate<byte> (n * Encoding.packedSize)
        let regrets = Array.zeroCreate<float32> (n * Model.outputSize)
        for i in 0 .. n - 1 do
            AdvantageSampleStore.readPacked (int64 i * store.Count / int64 n) encodings regrets i store
        regrets |> Array.exists (fun regret -> abs regret > 2.001f)

    /// Scales the regrets in the given row, from a store that isn't scaled, as Hearts.Generate now does.
    let scaleRow (absolute : float32) relative (encodings : byte[]) (regrets : float32[]) iRow =
        let factor = if relative = 0.0 then 1f else readGameScores encodings iRow |> getFactor relative |> float32
        for i in iRow * Model.outputSize .. (iRow + 1) * Model.outputSize - 1 do
            regrets[i] <- regrets[i] * factor * absolute
