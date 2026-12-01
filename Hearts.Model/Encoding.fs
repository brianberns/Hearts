namespace Hearts.Model

open PlayingCards
open Hearts

module Card =

    /// Rank of lowest card in the deck.
    let private minRank =
        Seq.min Enum.getValues<Rank>

    /// Converts the given card to an integer, 0..N-1,
    /// where N is number of cards in the deck.
    let toIndex (card : Card) =
        let index =
            (int card.Suit * Rank.numRanks)
                + int card.Rank - int minRank
        assert(index >= 0)
        assert(index < Card.numCards)
        index

/// Encoded value for input to a model.
type Encoding = bool[]

module Encoding =

    /// Encodes the given (card, value) pairs as a vector
    /// in the deck size.
    let inline encodeCardValues pairs =
        let valueMap =
            pairs
                |> Seq.map (fun (card, value) ->
                    Card.toIndex card, value)
                |> Map
        [|
            for index = 0 to Card.numCards - 1 do
                valueMap
                    |> Map.tryFind index
                    |> Option.defaultValue
                        LanguagePrimitives.GenericZero   // encode to input type
        |]

    /// Encodes the given cards as a multi-hot vector
    /// in the deck size.
    let encodeCards cards =
        let flags = Array.zeroCreate Card.numCards
        for index in Seq.map Card.toIndex cards do
            flags[index] <- true   // use mutation for speed
        flags

    /// Encodes the given exchange direction as a one-hot
    /// vector in the number of exchange directions.
    let encodeExchangeDirection dir =
        [|
            for d in Enum.getValues<ExchangeDirection> do
                d = dir
        |]

    /// Encodes the given pass as a multi-hot vector in
    /// the deck size.
    let encodePass passOpt =
        let cards : Pass =
            passOpt
                |> Option.defaultValue Set.empty
        assert(cards.Count <= Pass.numCards)
        encodeCards cards

    /// Encodes cards played in the given tricks as multi-
    /// hot vectors for each player.
    let encodePlays player tricks =
        let seatPlayMap =
            Array.init Seat.numSeats (fun _ ->
                ResizeArray(ClosedDeal.numCardsPerHand))
        for trick in tricks do        
            for seat, card in Trick.plays trick do
                seatPlayMap[int seat].Add(card)
        [|
            for seat in Seat.cycle player do
                yield! encodeCards seatPlayMap[int seat]
        |]

    /// Encodes each card in the given current trick as
    /// a one-hot vector in the deck size and concatenates
    /// those vectors.
    let encodeTrick trickOpt =
        let cards =
            trickOpt
                |> Option.map (_.Cards >> Seq.toArray)
                |> Option.defaultValue Array.empty
        assert(cards.Length < Seat.numSeats)
        [|
            for iCard = 0 to Seat.numSeats - 2 do
                yield!
                    if iCard < cards.Length then
                        Some cards[cards.Length - 1 - iCard]   // unreverse into chronological order
                    else None
                    |> Option.toArray
                    |> encodeCards
        |]

    /// Encodes the given voids as a multi-hot vector in the
    /// number of suits times the number of other seats.
    let encodeVoids player voids =
        let flags =
            Array.zeroCreate ((Seat.numSeats - 1) * Suit.numSuits)
        for seat, suit in voids do
            if seat <> player then
                let suitOffset = (Seat.numSeats - 1) * int suit
                let seatOffset =
                    ((int seat - int player - 1) + Seat.numSeats)
                        % Seat.numSeats
                flags[suitOffset + seatOffset] <- true   // use mutation for speed
        flags

    /// Encodes the given value as a "thermometer". If the value
    /// exceeds the given size, all flags are set, but no error
    /// occurs.
    let encodeThermometer size value =
        Array.init size (fun i -> value > i)

    /// Encodes the given score as thermometers relative to
    /// the given player.
    let encodeScore size player score =
        assert(score.Points.Length = Seat.numSeats)
        [|
            for seat in Seat.cycle player do
                yield! encodeThermometer size score[seat]
        |]

    /// Encodes the given deal score as thermometers relative
    /// to the given player.
    let encodeDealScore =
        encodeScore ClosedDeal.numPointsPerDeal

    /// The maximum number of points expected to occur in a game.
    /// This is not a hard cap, but should rarely be exceeded.
    let gameScoreCap =
        GameScore.endThreshold + ClosedDeal.numPointsPerDeal

    /// Encodes the given game score as thermometers relative
    /// to the given player.
    let encodeGameScore =
        encodeScore gameScoreCap

    /// Total encoded length of an info set.
    let encodedLength =
        Card.numCards                                         // current player's hand
            + ExchangeDirection.numDirections                 // exchange direction
            + Card.numCards                                   // outgoing pass
            + Card.numCards                                   // incoming pass
            + Seat.numSeats * Card.numCards                   // cards previously played by each player
            + (Seat.numSeats - 1) * Card.numCards             // current trick
            + (Seat.numSeats - 1) * Suit.numSuits             // voids
            + (Seat.numSeats * ClosedDeal.numPointsPerDeal)   // deal score
            + (Seat.numSeats * gameScoreCap)                  // game score

    /// Encodes the given info set as a vector.
    let encode infoSet : Encoding =
        let flags =
            [|
                yield! encodeCards infoSet.Hand               // current player's hand
                yield! encodeExchangeDirection                // exchange direction
                        infoSet.Deal.ExchangeDirection
                yield! encodePass infoSet.OutgoingPassOpt     // outgoing pass
                yield! encodePass infoSet.IncomingPassOpt     // incoming pass
                yield! encodePlays                            // cards previously played by each player
                    infoSet.Player infoSet.Deal.CompletedTricks
                yield! encodeTrick                            // current trick
                    infoSet.Deal.CurrentTrickOpt
                yield! encodeVoids                            // voids
                    infoSet.Player infoSet.Deal.Voids
                yield! encodeDealScore                        // deal score
                    infoSet.Player infoSet.Deal.Score
                yield! encodeGameScore                        // game score
                    infoSet.Player infoSet.GameScore
            |]
        assert(flags.Length = encodedLength)
        flags

    /// Converts the given encoding to an array of float32.
    let toFloat32Array (encoding : Encoding) =
        encoding
            |> Array.map (fun flag ->
                if flag then 1f else 0f)

    /// Number of bytes in a packed encoding at one bit per
    /// flag, rounded up to a whole byte.
    let packedSize = (encodedLength + 7) / 8

    /// Packs the given encoding into bytes: bit i of byte j
    /// holds flag 8j + i.
    let pack (encoding : Encoding) =
        let bytes = Array.zeroCreate packedSize
        for k = 0 to encoding.Length - 1 do
            if encoding[k] then
                bytes[k / 8] <- bytes[k / 8] ||| (1uy <<< (k % 8))   // use mutation for speed
        bytes

    open TorchSharp

    /// Unpacks the given packed encodings ([n, packedSize]) into
    /// rows of 0s and 1s ([n, encodedLength]), on their device.
    let unpackMany (packed : torch.Tensor) =
        let device = packed.device

            // [1, 1, 8] tensor holding 1, 2, 4, ..., 128.
            // Both tensors are named, so neither is finalized during a native call. See https://github.com/dotnet/TorchSharp/issues/1583.
        use maskValues =
            torch.tensor([| for i in 0 .. 7 -> 1uy <<< i |], device = device)
        use masks = maskValues.reshape(1L, 1L, 8L)

            // [n, bytes] -> [n, bytes, 1] -> [n, bytes, 8], where n is the # of encodings to unpack
        use bytes = packed.unsqueeze(-1)
        use bits = bytes.bitwise_and(masks)

            // masked bits (e.g. 64) -> bools (e.g. true) -> floats (e.g. 1.0)
        use zero = torch.tensor(0uy, device = device)
        use flags = bits.ne(zero)
        use floats = flags.to_type(torch.ScalarType.Float32)

            // [n, bytes, 8] -> [n, bytes * 8], then trim padding
        use rows = floats.reshape(packed.shape[0], -1L)
        rows.narrow(1, 0L, int64 encodedLength)
