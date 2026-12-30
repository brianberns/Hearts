namespace Hearts.Generate

open Hearts

/// Scales game-level payoffs, which are changes in a player's
/// chance of winning the game. Dividing by how much that chance
/// typically changes over a deal at the same game score makes
/// each deal equally important for each player, regardless of
/// score, so the model learns from every deal instead of mostly
/// from the high-stakes ones. The factor is fixed for a player
/// for a whole deal, so regret matching is unaffected.
/// Written by Claude.
module PayoffScale =

    /// Root mean square change over the next deal in each seat's
    /// chance of winning, by GameScore's model of a deal.
    let private getTypicalChanges getWinChances (score : Score) =
        let before : float32[] = getWinChances score
        let sums = Array.zeroCreate Seat.numSeats   // use mutation for speed
        for dealPoints, prob in GameScore.dealOutcomes do
            let after : float32[] =
                getWinChances (score + Score.ofPoints dealPoints)
            for i = 0 to Seat.numSeats - 1 do
                let change = float after[i] - float before[i]
                sums[i] <- sums[i] + prob * change * change
        Array.map sqrt sums

    /// Typical change at the start of a game, which is the same
    /// for every seat.
    let private initialChange =
        lazy
            (getTypicalChanges
                (WinChance.getWinChances Rules.arena)
                Score.zero)[0]

    /// Smallest typical change to divide by. Below this,
    /// rounding of the chances to float32 would show.
    let private minChange = 1e-6

    /// Number to multiply each seat's payoff by in a deal that
    /// starts at the given game score. The given function finds
    /// each seat's chance of winning at a game score.
    let getFactors settings getWinChances score =
        if settings.RelativePayoffScale = 0.0 then
            Array.replicate Seat.numSeats
                (float32 settings.AbsolutePayoffScale)
        else
            getTypicalChanges getWinChances score
                |> Array.map (fun change ->
                    let relative =
                        initialChange.Value / max minChange change
                    settings.AbsolutePayoffScale
                        * relative ** settings.RelativePayoffScale
                        |> float32)
