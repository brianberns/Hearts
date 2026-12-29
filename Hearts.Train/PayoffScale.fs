namespace Hearts.Train

open System
open System.Collections.Concurrent

open Hearts
open Hearts.Generate
open Hearts.Model

/// How much a seat's chance of winning the game typically
/// changes over one deal, given the game score. Dividing a
/// game-level payoff by this makes it the same size at every
/// score, so that a trailing player's choices don't vanish into
/// the network's error. The game score and the player are fixed
/// for a whole deal, so every regret at an information set is
/// divided by the same number, which leaves regret matching
/// unchanged.
/// Written by Claude.
module PayoffScale =

    /// Memoizes the given function of a sorted game score.
    let private memoize (f : int[] -> 'value) =
        let cache =
            ConcurrentDictionary<struct (int * int * int * int), 'value>()
        fun (sorted : int[]) ->
            let key =
                struct (sorted[0], sorted[1], sorted[2], sorted[3])
            cache.GetOrAdd(key, fun _ -> f sorted)

    /// Each seat's chance of winning the game.
    let private getWinChances =
        memoize (fun sorted ->
            WinChance.getWinChances
                Rules.arena (Score.ofPoints sorted))

    /// Root mean square change over the next deal in each seat's
    /// chance of winning. GameScore's model of a deal treats the
    /// seats alike, so their order doesn't matter.
    let private getTypicalChanges =
        memoize (fun sorted ->
            let before = getWinChances sorted
            let sums = Array.zeroCreate Seat.numSeats   // use mutation for speed
            for dealPoints, prob in GameScore.dealOutcomes do
                let after = Array.map2 (+) sorted dealPoints
                let seats = Array.init Seat.numSeats id
                Array.Sort(after, seats)
                let chances = getWinChances after
                for i = 0 to Seat.numSeats - 1 do
                    let seat = seats[i]
                    let change =
                        float chances[i] - float before[seat]
                    sums[seat] <- sums[seat] + float prob * change * change
            Array.map sqrt sums)

    /// Smallest typical change to divide by. Below this,
    /// rounding of the chances to float32 would show.
    let private minChange = 1e-6

    /// Typical change for the first of the given game scores.
    let private getTypicalChange (points : int[]) =
        let sorted = Array.sort points
        let changes = getTypicalChanges sorted
        max minChange changes[Array.IndexOf(sorted, points[0])]

    /// Typical change at the start of a game.
    let private initialChange =
        lazy getTypicalChange (Array.zeroCreate Seat.numSeats)

    /// Index of the first game score flag in an encoding.
    let private gameScoreStart =
        Encoding.encodedLength
            - Seat.numSeats * Encoding.gameScoreCap

    /// Game scores in the given row of packed encodings,
    /// starting with the player's own.
    let private readGameScores (encodings : byte[]) iRow =
        let rowStart = iRow * Encoding.packedSize
        Array.init Seat.numSeats (fun iSeat ->
            let start =
                gameScoreStart + iSeat * Encoding.gameScoreCap
            let mutable points = 0   // use mutation for speed
            for k = start to start + Encoding.gameScoreCap - 1 do
                let flag = 1uy <<< (k % 8)
                if encodings[rowStart + k / 8] &&& flag <> 0uy then
                    points <- points + 1
            points)

    /// Rescales the game-level regrets in the given row. Regrets
    /// at the start of a game are unchanged.
    let rescale (encodings : byte[]) (regrets : float32[]) iRow =
        let factor =
            let change =
                getTypicalChange (readGameScores encodings iRow)
            float32 (initialChange.Value / change)
        let start = iRow * Model.outputSize
        for i = start to start + Model.outputSize - 1 do
            regrets[i] <- regrets[i] * factor
