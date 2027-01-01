namespace Hearts.Web.Client

open Fable.Core
open Fable.Core.JsInterop
open Feliz

open PlayingCards
open Hearts

/// A sheet that covers part of the screen.
type Sheet =

    /// Settings and links.
    | Menu

    /// Score, cards played and voids.
    | Details

    /// Rules of the game.
    | Rules

module Pace =

    /// Time for a card to move, in milliseconds.
    let moveTime speed =
        600 - speed |> max 100 |> min 1200

    /// Adjusts a pause, given for the default speed.
    let pause speed milliseconds =
        float milliseconds * float (moveTime speed) / 300.0
            |> int
            |> max (moveTime speed)

    /// Largest slider position. (The smallest is 0.)
    let maxPosition = 500

    /// Speed at and above which the slider's position is the speed itself. Below it, each step
    /// of the slider changes the speed by three, to make room for very slow play.
    let private defaultSpeed = (Settings.create ()).AnimationSpeed

    /// Speed at the given slider position.
    let ofPosition position =
        if position >= defaultSpeed then position
        else defaultSpeed - 3 * (defaultSpeed - position)

    /// Slider position for the given speed.
    let toPosition speed =
        if speed >= defaultSpeed then speed
        else defaultSpeed - (defaultSpeed - speed) / 3

module View =

    /// Address of a card image.
    [<Import("cardImage", "./cardImages.js")>]
    let private cardImage (name : string) : string = jsNative

    let private seatName = Table.seatName

    let private suitName = function
        | Suit.Clubs -> "clubs"
        | Suit.Diamonds -> "diamonds"
        | Suit.Hearts -> "hearts"
        | _ -> "spades"

    let private rankName = function
        | Rank.Jack -> "jack"
        | Rank.Queen -> "queen"
        | Rank.King -> "king"
        | Rank.Ace -> "ace"
        | rank -> string (int rank)

    let private cardName (card : Card) =
        $"{rankName card.Rank} of {suitName card.Suit}"

    /// Rank as printed on a card.
    let private rankText rank =
        if rank = Rank.Ten then "10" else string (Rank.toChar rank)

    let private suitClass (suit : Suit) =
        match suit with
            | Suit.Hearts | Suit.Diamonds -> "red"
            | _ -> "black"

    let private directionName = function
        | ExchangeDirection.Left -> "left"
        | ExchangeDirection.Right -> "right"
        | _ -> "across"

    /// All cards, in the order of the user's hand, so that the Tab key follows it.
    let private orderedCards =
        Card.allCards |> Array.sortBy Place.sortKey

    /// Cards received by the user in the exchange, if any.
    let private received (table : Table) =
        match table.Phase, table.Game.Deal.ExchangeOpt with
            | Reviewing, Some exchange ->
                Exchange.getPassOpts
                    Table.user
                    table.Game.Deal.ClosedDeal.ExchangeDirection
                    exchange
                    |> snd
                    |> Option.defaultValue Set.empty
            | _ -> Set.empty

    /// Face of a card: a picture if there's room for one, or else large print.
    let private face isCompact (card : Card) =
        if isCompact then
            Html.div [
                prop.className [ "face"; "print"; suitClass card.Suit ]
                prop.children [
                    Html.span [
                        prop.className "corner"
                        prop.children [
                            Html.b (rankText card.Rank)
                            Html.i (string (Suit.toChar card.Suit))
                        ]
                    ]
                    Html.span [
                        prop.className "pip"
                        prop.text (string (Suit.toChar card.Suit))
                    ]
                ]
            ]
        else
            Html.img [
                prop.className "face"
                prop.src (cardImage $"{Rank.toChar card.Rank}{Suit.toLetter card.Suit}")
                prop.alt ""
                prop.draggable false
            ]

    /// All 52 cards. Each is a single element that moves from place to place.
    let private cards layout (table : Table) dispatch =
        let places = Place.ofTable table
        let nTop = Place.topRowCount table
        let received = received table
        let isFreshDeal =   // deal cards one after another
            table.Passes.IsEmpty
                && table.Phase <> Reviewing
                && ClosedDeal.numCardsPlayed table.Game.Deal.ClosedDeal = 0
        let legalPlays = Table.legalPlays table
        [
            for card in orderedCards do
                let place = places[card]
                let isUsers =
                    match place with
                        | InHand (seat, _, _) -> seat = Table.user
                        | _ -> false
                let isSelected, isTappable, isDimmed =
                    match table.Phase with
                        | Passing (selected, confirmed) ->
                            selected.Contains(card), isUsers && not confirmed, false
                        | Playing | TrickTaken when Table.isUserTurn table ->
                            false, isUsers, isUsers && not (legalPlays.Contains(card))
                        | _ -> received.Contains(card), false, false
                let box = Layout.cardBox layout nTop place isSelected
                Html.button [
                    prop.key card.String
                    prop.type' "button"
                    prop.className [
                        "card"
                        if box.IsFaceUp then "up"
                        if isTappable then "tappable"
                        if isDimmed then "dimmed"
                        if isSelected then "selected"
                        if not box.IsVisible then "gone"
                    ]
                    prop.style [
                        style.width (length.px layout.CardWidth)
                        style.height (length.px layout.CardHeight)
                        style.zIndex box.Z
                        style.custom (
                            "transform",
                            $"translate({box.X - layout.CardWidth / 2.0}px, {box.Y - layout.CardHeight / 2.0}px) scale({box.Scale})")
                        match place with
                            | InHand (seat, _, _)
                                when table.IsRearranging && seat <> Table.user ->
                                style.custom ("transitionProperty", "none")
                            | InHand (_, i, _) when isFreshDeal && not isSelected ->
                                style.custom ("transitionDelay", $"{i * 12}ms")
                            | _ -> ()
                    ]
                    if isUsers then
                        prop.ariaLabel (cardName card)
                        prop.custom ("aria-disabled", not isTappable || isDimmed)
                        match table.Phase with
                            | Passing _ -> prop.custom ("aria-pressed", isSelected)
                            | _ -> ()
                    else
                        prop.ariaHidden true
                    prop.tabIndex (if isTappable then 0 else -1)
                    if isTappable then
                        prop.onClick (fun _ -> dispatch (CardTapped card))
                    prop.children [
                        Html.div [
                            prop.className "sides"
                            prop.children [
                                face layout.IsCompact card
                                Html.img [
                                    prop.className "back"
                                    prop.src (cardImage "Back")
                                    prop.alt ""
                                    prop.draggable false
                                ]
                            ]
                        ]
                    ]
                ]
        ]

    /// A player's name and score.
    let private plate layout (table : Table) seat =
        let isTurn =
            match table.Phase with
                | Passing _ | Playing ->
                    not (ClosedDeal.isComplete table.Game.Deal.ClosedDeal)
                        && OpenDeal.currentPlayer table.Game.Deal = seat
                | _ -> false
        Html.div [
            prop.key (seatName seat)
            prop.className [
                "plate"
                if isTurn then "turn"
            ]
            if seat <> Table.user then
                let x, y = Layout.platePosition layout seat
                prop.style [
                    style.custom ("left", $"{x}px")
                    style.custom ("top", $"{y}px")
                ]
            prop.children [
                Html.span [
                    prop.className "name"
                    prop.text (seatName seat)
                ]
                Html.span [
                    prop.className "points"
                    prop.title "Points this deal, and in the game before it"
                    prop.children [
                        Html.b table.Game.Deal.ClosedDeal.Score[seat]
                        Html.span $" · {table.Game.Score[seat]}"
                    ]
                ]
            ]
        ]

    /// Button in the prompt row.
    let private action (text : string) isEnabled event dispatch =
        Html.button [
            prop.type' "button"
            prop.className "action"
            prop.disabled (not isEnabled)
            prop.onClick (fun _ -> dispatch event)
            prop.text text
        ]

    /// Tells the user what to do next.
    let private prompt (table : Table) dispatch =
        let say (text : string) =
            Html.span [
                prop.className "say"
                prop.text text
            ]
        if table.Failed then
            React.Fragment [
                say "No answer from server"
                action "Try again" true RetryRequested dispatch
            ]
        else
            match table.Phase with
                | Passing (selected, false) ->
                    let dir =
                        directionName table.Game.Deal.ClosedDeal.ExchangeDirection
                    let nRemaining = Pass.numCards - selected.Count
                    if nRemaining = 0 then
                        action $"Pass {dir}" true PassConfirmed dispatch
                    else
                        let sCards = if nRemaining = 1 then "card" else "cards"
                        let sMore = if nRemaining < Pass.numCards then " more" else ""
                        say $"Choose {nRemaining}{sMore} {sCards} to pass {dir}"
                | Passing (_, true) | Exchanging ->
                    say "Passing…"
                | Reviewing ->
                    React.Fragment [
                        say "You received these"
                        action "Accept" true PassAccepted dispatch
                    ]
                | (Playing | TrickTaken) when Table.isUserTurn table ->
                    match table.NoticeOpt with
                        | Some notice ->
                            Html.span [
                                prop.className "say notice"
                                prop.text notice
                            ]
                        | None -> say "Your play"
                | _ -> Html.none

    /// Cards played so far, and suits that players are known to be out of.
    let private details (table : Table) =
        let deal = table.Game.Deal
        let hand = Place.userHand table
        let suits = [ Suit.Spades; Suit.Hearts; Suit.Diamonds; Suit.Clubs ]
        let ranks = Enum.getValues<Rank> |> Array.rev
        let suitHeader (suit : Suit) =
            Html.th [
                prop.className (suitClass suit)
                prop.scope "row"
                prop.ariaLabel (suitName suit)
                prop.text (string (Suit.toChar suit))
            ]
        [
            Html.section [
                prop.key "score"
                prop.className "score"
                prop.children [
                    Html.h2 "Score"
                    Html.table [
                        Html.thead [
                            Html.tr [
                                Html.th ""
                                Html.th "Deal"
                                Html.th "Game"
                                Html.th "Won"
                            ]
                        ]
                        Html.tbody [
                            for seat in Seat.allSeats do
                                Html.tr [
                                    prop.key (seatName seat)
                                    prop.children [
                                        Html.th [
                                            prop.scope "row"
                                            prop.text (seatName seat)
                                        ]
                                        Html.td deal.ClosedDeal.Score[seat]
                                        Html.td table.Game.Score[seat]
                                        Html.td table.State.GamesWon[seat]
                                    ]
                                ]
                        ]
                    ]
                ]
            ]
            Html.section [
                prop.key "played"
                prop.className "played"
                prop.children [
                    Html.h2 "Cards"
                    Html.table [
                        Html.tbody [
                            for suit in suits do
                                Html.tr [
                                    prop.key (suitName suit)
                                    prop.children [
                                        suitHeader suit
                                        for rank in ranks do
                                            let card = Card.create rank suit
                                            let status, meaning =
                                                if hand.Contains(card) then
                                                    "mine", "in your hand"
                                                elif deal.ClosedDeal.UnplayedCards.Contains(card) then
                                                    "out", "not played"
                                                else "done", "played"
                                            Html.td [
                                                prop.key (int rank)
                                                prop.className status
                                                prop.title $"{cardName card}: {meaning}"
                                                prop.text (rankText rank)
                                            ]
                                    ]
                                ]
                        ]
                    ]
                    Html.p [
                        prop.className "legend"
                        prop.children [
                            Html.span [ prop.className "out"; prop.text "still out" ]
                            Html.span [ prop.className "mine"; prop.text "yours" ]
                            Html.span [ prop.className "done"; prop.text "played" ]
                        ]
                    ]
                ]
            ]
            Html.section [
                prop.key "voids"
                prop.className "voids"
                prop.children [
                    Html.h2 "Known to be out of"
                    Html.table [
                        Html.tbody [
                            for seat in Seat.allSeats do
                                if seat <> Table.user then
                                    Html.tr [
                                        prop.key (seatName seat)
                                        prop.children [
                                            Html.th [
                                                prop.scope "row"
                                                prop.text (seatName seat)
                                            ]
                                            for suit in suits do
                                                let isVoid =
                                                    deal.ClosedDeal.Voids.Contains(seat, suit)
                                                Html.td [
                                                    prop.key (suitName suit)
                                                    prop.className [
                                                        suitClass suit
                                                        if isVoid then "void" else "unknown"
                                                    ]
                                                    prop.ariaLabel (
                                                        if isVoid then $"out of {suitName suit}"
                                                        else "")
                                                    prop.text (string (Suit.toChar suit))
                                                ]
                                        ]
                                    ]
                        ]
                    ]
                ]
            ]
        ]

    /// Results of a finished deal, and of the game if it's over.
    let private results (table : Table) dispatch =
        let results = Table.results table
        let isGameOver = not results.Winners.IsEmpty
        let dealMessage =
            match results.ShooterOpt with
                | Some shooter -> $"{seatName shooter} shot the moon! 🌕"
                | None -> "Deal is over"
        let title =
            if isGameOver then
                let winners =
                    results.Winners
                        |> Seq.map seatName
                        |> String.concat " and "
                let verb = if results.Winners.Count > 1 then "win" else "wins"
                $"{winners} {verb} the game! 🏆"
            else dealMessage
        Html.div [
            prop.className "backdrop"
            prop.children [
                Html.div [
                    prop.className [
                        "results"
                        if results.ShooterOpt.IsSome then "moon"
                    ]
                    prop.role "dialog"
                    prop.custom ("aria-modal", true)
                    prop.ariaLabel title
                    prop.children [
                        Html.h1 title
                        if isGameOver && results.ShooterOpt.IsSome then
                            Html.p dealMessage
                        Html.table [
                            Html.thead [
                                Html.tr [
                                    Html.th ""
                                    Html.th "Deal"
                                    Html.th "Game"
                                    if isGameOver then Html.th "Won"
                                ]
                            ]
                            Html.tbody [
                                for seat in Seat.allSeats do
                                    Html.tr [
                                        prop.key (seatName seat)
                                        if results.Winners.Contains(seat) then
                                            prop.className "winner"
                                        prop.children [
                                            Html.th (seatName seat)
                                            Html.td results.Points[seat]
                                            Html.td results.GameScore[seat]
                                            if isGameOver then
                                                Html.td results.GamesWon[seat]
                                        ]
                                    ]
                            ]
                        ]
                        Html.button [
                            prop.type' "button"
                            prop.className "action"
                            prop.autoFocus true
                            prop.onClick (fun _ -> dispatch NextDealRequested)
                            prop.text (if isGameOver then "New game" else "Next deal")
                        ]
                    ]
                ]
            ]
        ]

    /// Describes the current trick to a screen reader.
    let private announcement (table : Table) =
        match Place.shownTrickOpt table with
            | Some trick ->
                Trick.plays trick
                    |> Seq.map (fun (seat, card) -> $"{seatName seat}: {cardName card}")
                    |> String.concat ", "
            | None -> ""

    /// Settings and links.
    let private menu speed setSpeed setSheet =
        [
            Html.label [
                prop.key "speed"
                prop.children [
                    Html.span "Speed"
                    Html.input [
                        prop.type' "range"
                        prop.min 0
                        prop.max Pace.maxPosition
                        prop.value (Pace.toPosition speed)
                        prop.onChange (fun (value : float) -> setSpeed (Pace.ofPosition (int value)))
                    ]
                ]
            ]
            Html.button [
                prop.key "rules"
                prop.type' "button"
                prop.className "link"
                prop.onClick (fun _ -> setSheet (Some Sheet.Rules))
                prop.text "Rules"
            ]
            Html.span [
                prop.key "separator"
                prop.className "separator"
                prop.ariaHidden true
                prop.text "|"
            ]
            Html.a [
                prop.key "source"
                prop.href "https://github.com/brianberns/Hearts"
                prop.target "_blank"
                prop.rel "noopener"
                prop.text "Source code"
            ]
        ]

    /// The direction of the pass, and whether hearts are broken, on the current deal.
    let private status (table : Table) =
        let deal = table.Game.Deal.ClosedDeal
        let arrow, pass =
            match deal.ExchangeDirection with
                | ExchangeDirection.Hold -> "", "No pass"
                | dir ->
                    let arrow =
                        match dir with
                            | ExchangeDirection.Left -> "←"
                            | ExchangeDirection.Right -> "→"
                            | _ -> "↑"
                    arrow, $"Pass {directionName dir}"
        Html.div [
            prop.className "status"
            prop.children [
                Html.span [
                    prop.className "pass"
                    prop.children [
                        if arrow <> "" then
                            Html.span [
                                prop.className "arrow"
                                prop.ariaHidden true
                                prop.text arrow
                            ]
                        Html.span pass
                    ]
                ]
                Html.span [
                    prop.className [
                        "hearts"
                        if deal.HeartsBroken then "broken"
                    ]
                    prop.title (
                        if deal.HeartsBroken then "Hearts are broken"
                        else "Hearts are not broken")
                    prop.children [
                        Html.span [
                            prop.className "heart"
                            prop.ariaHidden true
                            prop.text (string (Suit.toChar Suit.Hearts))
                        ]
                        Html.span (if deal.HeartsBroken then "Broken" else "Not broken")
                    ]
                ]
            ]
        ]

    /// Button that opens a sheet.
    let private opener (text : string) sheet openSheetOpt setSheet =
        let isOpen = (openSheetOpt = Some sheet)
        Html.button [
            prop.type' "button"
            prop.className "link"
            prop.ariaExpanded isOpen
            prop.onClick (fun _ -> setSheet (if isOpen then None else Some sheet))
            prop.text text
        ]

    /// The entire screen.
    let table layout speed setSpeed sheetOpt setSheet (table : Table) dispatch =
        Html.main [
            prop.className [
                if layout.IsCompact then "compact" else "roomy"
                if layout.NumRows = 1 then "one-row"
            ]
            prop.style [
                style.custom ("height", $"{layout.Height}px")
                style.custom ("--move", $"{Pace.moveTime speed}ms")
            ]
            prop.children [

                Html.header [
                    if layout.IsCompact then
                        prop.style [ style.custom ("height", $"{Layout.barHeight}px") ]
                    prop.children [
                        if layout.IsCompact then
                            opener "Menu" Menu sheetOpt setSheet
                            status table
                        else
                            status table
                            Html.nav (menu speed setSpeed setSheet)
                        if not layout.IsPanelDocked then
                            opener "Details" Details sheetOpt setSheet
                    ]
                ]

                for seat in Seat.allSeats do
                    if seat <> Table.user then plate layout table seat

                Html.div [
                    prop.className "prompt"
                    prop.style [
                        style.custom ("top", $"{layout.PromptTop}px")
                        style.custom ("height", $"{layout.PromptHeight}px")
                    ]
                    prop.children [
                        plate layout table Table.user
                        Html.div [
                            prop.className "message"
                            prop.role "status"
                            prop.children [ prompt table dispatch ]
                        ]
                    ]
                ]

                Html.div [
                    prop.className "cards"
                    prop.children (cards layout table dispatch)
                ]

                Html.div [
                    prop.className "sr-only"
                    prop.custom ("aria-live", "polite")
                    prop.text (announcement table)
                ]

                if layout.IsPanelDocked then
                    Html.aside [
                        prop.className "docked"
                        prop.children (details table)
                    ]

                match sheetOpt with
                    | Some sheet when
                        (match sheet with
                            | Menu -> layout.IsCompact
                            | Details -> not layout.IsPanelDocked
                            | Sheet.Rules -> true) ->
                        let name = (string sheet).ToLower()
                        Html.div [
                            prop.className "backdrop sheet"
                            prop.onClick (fun e ->
                                if e.target = e.currentTarget then setSheet None)
                            prop.onKeyDown (fun e ->
                                if e.key = "Escape" then setSheet None)
                            prop.children [
                                Html.aside [
                                    prop.className name
                                    prop.role "dialog"
                                    prop.custom ("aria-modal", true)
                                    prop.ariaLabel name
                                    prop.children [
                                        match sheet with
                                            | Menu ->
                                                yield! menu speed setSpeed setSheet
                                            | Details ->
                                                yield! details table
                                            | Sheet.Rules ->
                                                Html.iframe [
                                                    prop.key "rules"
                                                    prop.src "rules.html"
                                                    prop.title "Rules of Hearts"
                                                ]
                                        Html.button [
                                            prop.key "close"
                                            prop.type' "button"
                                            prop.className "action"
                                            prop.autoFocus true
                                            prop.onClick (fun _ -> setSheet None)
                                            prop.text "Close"
                                        ]
                                    ]
                                ]
                            ]
                        ]
                    | _ -> ()

                if table.Phase = DealOver then
                    results table dispatch
            ]
        ]
