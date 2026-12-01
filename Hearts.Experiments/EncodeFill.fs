namespace Hearts.Experiments

open PlayingCards
open Hearts
open Hearts.Model

/// A prototype of Encoding.encode that writes every part of the encoding into one array, instead of
/// building it from nested array expressions. Its result must equal Encoding.encode's exactly (checked
/// by inferprof). In genidle (2026-11-30) it made a deal batch about 1 s faster (13.6 s against 14.6 s).
module EncodeFill =

    /// Exchange directions, in the order Encoding.encodeExchangeDirection uses.
    let private directions = Enum.getValues<ExchangeDirection> |> Seq.toArray

    /// Sets the flags of the given cards in the deck-sized block at the given offset.
    let private fillCards (flags : bool[]) offset (cards : seq<Card>) =
        for card in cards do
            flags[offset + Card.toIndex card] <- true

    /// Sets a thermometer for each player's score, relative to the given player.
    let private fillScore (flags : bool[]) offset size player (score : Score) =
        for iSeat, seat in Seq.indexed (Seat.cycle player) do
            let value = score[seat]
            for i in 0 .. min value size - 1 do
                flags[offset + iSeat * size + i] <- true

    /// Encodes the given info set, as Encoding.encode does.
    let encode (infoSet : InformationSet) : Encoding =
        let flags = Array.zeroCreate Encoding.encodedLength
        let player = infoSet.Player
        let deal = infoSet.Deal

            // offsets of each part, in Encoding.encode's order
        let oHand = 0
        let oDir = oHand + Card.numCards
        let oOutgoing = oDir + ExchangeDirection.numDirections
        let oIncoming = oOutgoing + Card.numCards
        let oPlays = oIncoming + Card.numCards
        let oTrick = oPlays + Seat.numSeats * Card.numCards
        let oVoids = oTrick + (Seat.numSeats - 1) * Card.numCards
        let oDealScore = oVoids + (Seat.numSeats - 1) * Suit.numSuits
        let oGameScore = oDealScore + Seat.numSeats * ClosedDeal.numPointsPerDeal

        fillCards flags oHand infoSet.Hand
        flags[oDir + System.Array.IndexOf(directions, deal.ExchangeDirection)] <- true
        infoSet.OutgoingPassOpt |> Option.iter (fillCards flags oOutgoing)
        infoSet.IncomingPassOpt |> Option.iter (fillCards flags oIncoming)

            // cards played by each player, starting with this one
        for trick in deal.CompletedTricks do
            for seat, card in Trick.plays trick do
                let iSeat = Seat.getIndex seat player
                flags[oPlays + iSeat * Card.numCards + Card.toIndex card] <- true

            // current trick, in chronological order
        match deal.CurrentTrickOpt with
            | Some trick ->
                for iCard, card in Seq.indexed (List.rev trick.Cards) do
                    flags[oTrick + iCard * Card.numCards + Card.toIndex card] <- true
            | None -> ()

            // other players' voids
        for seat, suit in deal.Voids do
            if seat <> player then
                let suitOffset = (Seat.numSeats - 1) * int suit
                let seatOffset = ((int seat - int player - 1) + Seat.numSeats) % Seat.numSeats
                flags[oVoids + suitOffset + seatOffset] <- true

        fillScore flags oDealScore ClosedDeal.numPointsPerDeal player deal.Score
        fillScore flags oGameScore Encoding.gameScoreCap player infoSet.GameScore
        flags
