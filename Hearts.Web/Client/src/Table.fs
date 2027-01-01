namespace Hearts.Web.Client

open PlayingCards
open Hearts

/// What is happening at the table.
type Phase =

    /// Cards are being dealt.
    | Dealing

    /// Players are choosing cards to pass. The user can choose at any time, even
    /// while another player is passing.
    | Passing of selected : Set<Card> * confirmed : bool

    /// Everyone has passed, and the passed cards are still face down on the table.
    | Exchanging

    /// User is looking at the cards received.
    | Reviewing

    /// Waiting for a player to play a card.
    | Playing

    /// The last completed trick is still face up on the table.
    | TrickTaken

    /// All cards have been played.
    | DealOver

/// State of the table. Everything on the screen is derived from this.
type Table =
    {
        /// State that's kept between visits: scores, games won and the current deal.
        State : PersistentState

        /// What is happening.
        Phase : Phase

        /// Order in which each of the other players' hands is shown. This must never reveal
        /// anything about the cards, so see "bringToEnd" and "merge".
        Hands : Map<Seat, Card[]>

        /// Passed cards on the table, by passer, in the order shown.
        Passes : Map<Seat, Card[]>

        /// Another player's card has just been moved to the end of the hand, which the user
        /// must not see.
        IsRearranging : bool

        /// Identifies what the table is currently waiting for, so that a late answer to
        /// something else can be ignored.
        Step : int

        /// Another player couldn't be reached.
        Failed : bool

        /// Message for the user, if any.
        NoticeOpt : Option<string>
    }

    /// Current deal, and the game score when it started.
    member table.Game = table.State.Game

/// Something that happened.
type TableEvent =

    /// Cards have been dealt.
    | Dealt

    /// User tapped a card in hand.
    | CardTapped of Card

    /// User confirmed the cards to pass.
    | PassConfirmed

    /// The passed cards have been on the table long enough.
    | PassesSeen of step : int

    /// User accepted the cards received.
    | PassAccepted

    /// Another player chose a card to pass or play.
    | ActionChosen of step : int * Card

    /// The chosen card is at the end of the player's hand, ready to be passed or played.
    | ActionReady of step : int * Card

    /// Another player didn't answer.
    | ActionFailed of step : int

    /// User asked to try again after a failure.
    | RetryRequested

    /// The completed trick has been on the table long enough.
    | TrickSeen of step : int

    /// User is done with the results of a deal.
    | NextDealRequested

/// How long to wait.
type Delay =

    /// Time for the user to follow what's happening, in milliseconds. This depends on the
    /// animation speed.
    | Pause of int

    /// Exact time, in milliseconds.
    | Exactly of int

/// Something that needs to be done outside the table.
type Effect =

    /// Ask the current player for an action.
    | AskPlayer of step : int * Game

    /// Raise an event later.
    | After of Delay * TableEvent

    /// Keep the given state for the user's next visit.
    | Save of PersistentState

    /// Log what the model would do as the user.
    | LogHint of Game

    /// Log a message.
    | Log of string

/// Results of a finished deal.
type DealResults =
    {
        /// Points taken by each player.
        Points : Score

        /// Player who shot the moon, if any.
        ShooterOpt : Option<Seat>

        /// Game score, including this deal.
        GameScore : Score

        /// Winners of the game, if it's over.
        Winners : Set<Seat>

        /// Number of games won by each player, including this one.
        GamesWon : Score
    }

module Table =

    /// The user's seat.
    let user = Seat.South

    /// Name of a seat.
    let seatName = function
        | Seat.West -> "West"
        | Seat.North -> "North"
        | Seat.East -> "East"
        | _ -> "South"

    /// Time allowed for dealing cards.
    let private dealTime = 600

    /// Time that passed cards stay on the table after everyone has passed.
    let private exchangeTime = 900

    /// Time a completed trick stays on the table.
    let private trickTime = 1000

    /// Time to draw a rearranged hand before a card leaves it.
    let private rearrangeTime = 30

    /// Time to wait for another player before giving up.
    let private patience = 20000

    /// Is it the user's turn?
    let isUserTurn (table : Table) =
        match table.Phase with
            | Passing _ | Playing | TrickTaken ->
                not (ClosedDeal.isComplete table.Game.Deal.ClosedDeal)
                    && OpenDeal.currentPlayer table.Game.Deal = user
            | _ -> false

    /// Is the exchange (if any) over?
    let private isExchangeOver deal =
        match deal.ExchangeOpt with
            | Some exchange -> Exchange.isComplete exchange
            | None -> true

    /// Updates the current deal.
    let private setDeal (game : Game) (table : Table) =
        { table with
            State = { table.State with DealOpt = Some game.Deal } }

    /// Moves a card to the end of another player's hand, trading places with the card there.
    /// Every card is then passed or played from the end, so that its place in the hand
    /// reveals nothing about it.
    let private bringToEnd card hand =
        let iCard = Array.findIndex ((=) card) hand
        let iLast = hand.Length - 1
        hand
            |> Array.mapi (fun i other ->
                if i = iCard then hand[iLast]
                elif i = iLast then card
                else other)

    /// Adds received cards to another player's hand. They always go to the same places,
    /// spread out so that they don't seem to be the next cards played.
    let private merge received hand =
        (hand, Array.indexed received)
            ||> Array.fold (fun hand (i, card) ->
                Array.insertAt (2 + 4 * i) card hand)

    /// Removes a card from the hand of a player, if it's not the user's.
    let private removeCard player card (table : Table) =
        match Map.tryFind player table.Hands with
            | Some hand ->
                { table with
                    Hands =
                        Map.add
                            player
                            (Array.filter ((<>) card) hand)
                            table.Hands }
            | None -> table

    /// Hint for the user's next action, if there's a choice.
    let private hint (table : Table) =
        let game = table.Game
        match table.Phase with
            | Passing (selected, false)
                when isUserTurn table && selected.Count < Pass.numCards ->
                let game =
                    (game, selected)
                        ||> Seq.fold (fun game card ->
                            Game.addPass card game)
                [ LogHint game ]
            | Playing | TrickTaken when isUserTurn table ->
                [ LogHint game ]
            | _ -> []

    /// Starts waiting for whatever comes next.
    let rec private proceed (table : Table) =
        let table =
            { table with
                Step = table.Step + 1
                Failed = false }
        let ask () =
            table,
            [
                AskPlayer (table.Step, table.Game)
                After (Exactly patience, ActionFailed table.Step)
            ]
        match table.Phase with
            | Dealing ->
                table, [ After (Pause dealTime, Dealt) ]
            | Passing (selected, true) when isUserTurn table ->
                passed selected table
            | Playing when ClosedDeal.isComplete table.Game.Deal.ClosedDeal ->
                { table with Phase = DealOver }, []
            | Passing _ | Playing ->
                if isUserTurn table then table, hint table
                else ask ()
            | TrickTaken ->
                table,
                [
                    After (Pause trickTime, TrickSeen table.Step)
                    yield! hint table   // user can lead without waiting
                ]
            | Exchanging ->
                table, [ After (Pause exchangeTime, PassesSeen table.Step) ]
            | Reviewing | DealOver ->
                table, []

    /// Passes cards, and then continues.
    and private passed (cards : seq<Card>) (table : Table) =
        let passer = OpenDeal.currentPlayer table.Game.Deal
        let game =
            (table.Game, cards)
                ||> Seq.fold (fun game card ->
                    Game.addPass card game)
        let isOver = isExchangeOver game.Deal
        let table =
            (table, cards)
                ||> Seq.fold (fun table card ->
                    let pass =
                        Map.tryFind passer table.Passes
                            |> Option.defaultValue Array.empty
                    { removeCard passer card table with
                        Passes =
                            Map.add
                                passer
                                (Array.append pass [| card |])
                                table.Passes })
        let table, effects =
            proceed
                { setDeal game table with
                    Phase = if isOver then Exchanging else table.Phase }
        table,
        [
            for card in cards do
                Log $"{seatName passer} passes {card}"
            if isOver then Save table.State   // too late to choose other cards
            yield! effects
        ]

    /// Plays a card.
    let private play card (table : Table) =
        let player = OpenDeal.currentPlayer table.Game.Deal
        let game = Game.addPlay Rules.web card table.Game
        let isTrickOver =
            ClosedDeal.numCardsPlayed game.Deal.ClosedDeal
                % Seat.numSeats = 0
        let table, effects =
            proceed
                { setDeal game (removeCard player card table) with
                    Phase = if isTrickOver then TrickTaken else Playing
                    NoticeOpt = None }
        table,
        [
            Log $"{seatName player} plays {card}"
            if isTrickOver then Save table.State   // a deal can be resumed only between tricks
            yield! effects
        ]

    /// Starts or resumes the current deal of the given state, dealing cards if necessary.
    let private start step (state : PersistentState) =
        let state, effects =
            match state.DealOpt with
                | Some _ -> state, []
                | None ->
                    let rng = Random(state.RandomState)
                    let message = $"Deal #{rng.State}"
                    let deal =
                        Deck.shuffle rng
                            |> OpenDeal.fromDeck
                                state.Dealer state.ExchangeDirection
                    let state =
                        { state with
                            RandomState = rng.State
                            DealOpt = Some deal }
                    state, [ Log message; Save state ]
        let phase =
            if ClosedDeal.numCardsPlayed state.Deal.ClosedDeal = 0 then Dealing
            else Playing
        let table, moreEffects =
            proceed
                {
                    State = state
                    Phase = phase
                    Hands =
                        state.Deal.UnplayedCardMap
                            |> Map.remove user
                            |> Map.map (fun _ hand -> Seq.toArray hand)
                    Passes = Map.empty
                    IsRearranging = false
                    Step = step
                    Failed = false
                    NoticeOpt = None
                }
        table, effects @ moreEffects

    /// Creates a table.
    let create state =
        start 0 state

    /// Results of a finished deal.
    let results (table : Table) =
        let closedDeal = table.Game.Deal.ClosedDeal
        let gameScore =
            match Game.tryUpdateScore Rules.web.MoonShotScoring table.Game with
                | Some game -> game.Score
                | None -> failwith "Incomplete deal"
        let winners = GameScore.findGameWinners Rules.web.TieGame gameScore
        {
            Points = closedDeal.Score
            ShooterOpt = ClosedDeal.tryFindShooter closedDeal
            GameScore = gameScore
            Winners = winners
            GamesWon =
                (table.State.GamesWon, winners)
                    ||> Seq.fold (fun score seat ->
                        score + Score.create seat 1)
        }

    /// State after a finished deal.
    let private nextState (table : Table) =
        let results = results table
        let isGameOver = not results.Winners.IsEmpty
        { table.State with
            GamesWon = results.GamesWon
            GameScore =
                if isGameOver then Score.zero else results.GameScore
            Dealer = Seat.next table.State.Dealer
            ExchangeDirection =
                if isGameOver then ExchangeDirection.Left   // new game always starts with Left passes
                else ExchangeDirection.next table.State.ExchangeDirection
            DealOpt = None }

    /// Cards that the user can play now.
    let legalPlays (table : Table) =
        match table.Phase with
            | (Playing | TrickTaken) when isUserTurn table ->
                let infoSet = Game.currentInfoSet Rules.web table.Game
                set infoSet.LegalActions
            | _ -> Set.empty

    /// Explains why the user can't play a card now.
    let private whyIllegal (table : Table) =
        let closedDeal = table.Game.Deal.ClosedDeal
        let hand = table.Game.Deal.UnplayedCardMap[user]
        match (ClosedDeal.currentTrick closedDeal).SuitLedOpt with
            | None when closedDeal.CompletedTricks.IsEmpty ->
                "The 2♣ leads the first trick"
            | None ->
                "Hearts haven't been broken yet"
            | Some suit when hand |> Seq.exists (fun card -> card.Suit = suit) ->
                $"You must follow suit: {Suit.toChar suit}"
            | Some _ ->
                "No points on the first trick"

    /// Handles a tap on a card in the user's hand.
    let private tap card (table : Table) =
        match table.Phase with
            | Passing (selected, false) ->
                let selected =
                    if selected.Contains(card) then selected.Remove(card)
                    elif selected.Count < Pass.numCards then selected.Add(card)
                    else selected
                let table = { table with Phase = Passing (selected, false) }
                table, hint table
            | _ when isUserTurn table ->
                if (legalPlays table).Contains(card) then play card table
                else { table with NoticeOpt = Some (whyIllegal table) }, []
            | _ -> table, []

    /// Responds to an event.
    let update event (table : Table) =
        match event, table.Phase with

            | Dealt, Dealing ->
                let phase =
                    if isExchangeOver table.Game.Deal then Playing
                    else Passing (Set.empty, false)
                proceed { table with Phase = phase }

            | CardTapped card, _ ->
                tap card table

            | PassConfirmed, Passing (selected, false)
                when selected.Count = Pass.numCards ->
                let table = { table with Phase = Passing (selected, true) }
                if isUserTurn table then proceed table
                else table, []   // pass when the user's turn comes

            | PassesSeen step, Exchanging when step = table.Step ->
                let dir = table.Game.Deal.ClosedDeal.ExchangeDirection
                proceed
                    { table with
                        Phase = Reviewing
                        Hands =
                            table.Hands
                                |> Map.map (fun seat hand ->
                                    let passer =
                                        ExchangeDirection.unapply seat dir
                                    merge table.Passes[passer] hand)
                        Passes = Map.empty }

            | PassAccepted, Reviewing ->
                proceed { table with Phase = Playing }

            | ActionChosen (step, card), (Passing _ | Playing)
                when step = table.Step ->
                let player = OpenDeal.currentPlayer table.Game.Deal
                let table =
                    { table with
                        Hands =
                            Map.add
                                player
                                (bringToEnd card table.Hands[player])
                                table.Hands
                        IsRearranging = true
                        Failed = false
                        Step = table.Step + 1 }
                table,
                [ After (Exactly rearrangeTime, ActionReady (table.Step, card)) ]

            | ActionReady (step, card), (Passing _ | Playing)
                when step = table.Step ->
                let table = { table with IsRearranging = false }
                match table.Phase with
                    | Passing _ -> passed [ card ] table
                    | _ -> play card table

            | ActionFailed step, (Passing _ | Playing) when step = table.Step ->
                { table with Failed = true }, []

            | RetryRequested, _ when table.Failed ->
                proceed table

            | TrickSeen step, TrickTaken when step = table.Step ->
                proceed { table with Phase = Playing }

            | NextDealRequested, DealOver ->
                start table.Step (nextState table)

            | _ -> table, []   // too late, or not applicable

/// Where a card is.
type Place =

    /// In the deck.
    | InDeck

    /// In a player's hand.
    | InHand of Seat * index : int * count : int

    /// Face down on the table, halfway between two players.
    | Passed of passer : Seat * receiver : Seat * index : int

    /// Played on the trick that's face up.
    | OnTable of Seat * order : int

    /// In a trick taken by a player.
    | Taken of Seat

module Place =

    /// Order of cards in the user's hand: alternating colors, high to low.
    let sortKey (card : Card) =
        let suitKey =
            match card.Suit with
                | Suit.Spades   -> 1
                | Suit.Hearts   -> 2
                | Suit.Clubs    -> 3
                | _             -> 4
        suitKey, -(int card.Rank)

    /// Cards that the user is holding. Passed cards that are still on the table aren't
    /// included, even if the user already owns them.
    let userHand (table : Table) =
        let onTable =
            table.Passes
                |> Map.toSeq
                |> Seq.collect snd
                |> set
        table.Game.Deal.UnplayedCardMap[Table.user] - onTable

    /// Most cards that fit comfortably in one row of the user's hand, when it's split.
    let private maxPerRow = 8

    /// Splits sorted cards into two rows, answering the number of cards in the top row.
    /// Breaks between suits, as evenly as possible, unless that makes a row too long.
    let splitRows (cards : Card[]) =
        let unevenness n = abs (cards.Length - 2 * n)
        let suitBreaks =
            [|
                for n = 1 to cards.Length - 1 do
                    if cards[n - 1].Suit <> cards[n].Suit
                        && max n (cards.Length - n) <= maxPerRow then
                        n
            |]
        if suitBreaks.Length > 0 then Array.minBy unevenness suitBreaks
        else cards.Length / 2

    /// Number of cards in the top row of the user's hand, when it's shown in two rows.
    /// Cards already played count when choosing the break, so that the others stay in
    /// their rows until they all fit in one.
    let topRowCount (table : Table) =
        let deal = table.Game.Deal
        let hand = userHand table
        if hand.Count < maxPerRow then 0
        else
            let played =
                ClosedDeal.tricks deal.ClosedDeal
                    |> Seq.collect Trick.plays
                    |> Seq.where (fst >> (=) Table.user)
                    |> Seq.map snd
            let cards =
                Seq.append hand played
                    |> Seq.sortBy sortKey
                    |> Seq.toArray
            cards
                |> Seq.take (splitRows cards)
                |> Seq.where hand.Contains
                |> Seq.length

    /// The trick that's face up on the table, if any.
    let shownTrickOpt (table : Table) =
        let closedDeal = table.Game.Deal.ClosedDeal
        match table.Phase with
            | TrickTaken -> List.tryHead closedDeal.CompletedTricks
            | _ -> closedDeal.CurrentTrickOpt

    /// Finds the place of every card.
    let ofTable (table : Table) =
        let closedDeal = table.Game.Deal.ClosedDeal
        if table.Phase = Dealing then
            Map [ for card in Card.allCards -> card, InDeck ]
        else
            Map [
                    // unplayed cards
                for seat in Seat.allSeats do
                    let cards =
                        if seat = Table.user then
                            userHand table |> Seq.sortBy sortKey |> Seq.toArray
                        else table.Hands[seat]
                    for i = 0 to cards.Length - 1 do
                        cards[i], InHand (seat, i, cards.Length)

                    // cards being passed
                for KeyValue(seat, pass) in table.Passes do
                    let receiver =
                        ExchangeDirection.apply seat closedDeal.ExchangeDirection
                    for i, card in Array.indexed pass do
                        card, Passed (seat, receiver, i)

                    // played cards
                let tricks =
                    match table.Phase with
                        | TrickTaken -> List.tail closedDeal.CompletedTricks
                        | _ -> closedDeal.CompletedTricks
                for trick in tricks do
                    let taker = (Trick.highPlayerOpt trick).Value
                    for card in trick.Cards do
                        card, Taken taker
                match shownTrickOpt table with
                    | Some trick ->
                        for i, (seat, card) in Seq.indexed (Trick.plays trick) do
                            card, OnTable (seat, i)
                    | None -> ()
            ]
