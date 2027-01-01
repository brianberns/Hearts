namespace Hearts.Web.Client

open Hearts

/// Edges of the screen that are covered by the phone itself (e.g. an iPhone's island), in
/// pixels.
type Insets =
    {
        Left : float
        Right : float
        Bottom : float
    }

/// Where things go on a screen of a given size, in pixels.
type Layout =
    {
        /// Size of the screen.
        Width : float
        Height : float

        /// Edges to avoid.
        Insets : Insets

        /// Is this a phone, or another small window?
        IsCompact : bool

        /// Is there room for the details beside the user's hand?
        IsPanelDocked : bool

        /// Size of a card in the user's hand.
        CardWidth : float
        CardHeight : float

        /// Number of rows in the user's hand, when it's full.
        NumRows : int

        /// Vertical distance between rows, relative to a card's height.
        RowStep : float

        /// Top of the user's hand.
        HandTop : float

        /// Distance that a selected card is raised.
        Raise : float

        /// Row that holds the user's score and prompt. There's room below it for raised cards.
        PromptTop : float
        PromptHeight : float

        /// Center of the current trick.
        TrickCenter : float * float
    }

/// How to draw a card.
type CardBox =
    {
        /// Center.
        X : float
        Y : float

        /// Size relative to a card in the user's hand.
        Scale : float

        /// Stacking order.
        Z : int

        IsFaceUp : bool
        IsVisible : bool
    }

module Layout =

    /// Height of the bar at the top of a phone's screen. (A larger screen has a panel in the
    /// corner instead.)
    let barHeight = 44.0

    /// Space taken by the panel in the top right corner of a larger screen, including the gap
    /// around it. (Its actual size is set by style.css.)
    let private cornerWidth, private cornerHeight = 258.0, 122.0

    /// Top of the area for cards.
    let private getTableTop isCompact =
        if isCompact then barHeight else 12.0

    /// Size of another player's cards, relative to the user's.
    let private otherScale = 0.6

    /// Half the height of a player's name and score, on two lines.
    let private plateHalfHeight = 26.0

    /// Space between a player's cards and name.
    let private plateGap = 12.0

    /// Space at the edges of the screen.
    let private margin = 8.0

    /// Space for the details on each side of the user's hand, when they're docked.
    let private panelWidth = 330.0

    /// Height-to-width ratio of a card.
    let private ratio = 88.0 / 63.0

    /// Lays out a screen of the given size.
    let create (width : float) (height : float) insets =
        let usableWidth = width - insets.Left - insets.Right
        let isCompact = width < 760.0 || height < 520.0
        let isPanelDocked = not isCompact && width >= 1180.0
        let numRows = if isCompact && width < 600.0 then 2 else 1
        let cardWidth =
            if not isCompact then
                min (height * 0.175 / ratio) (width * 0.115)   // leave space between hands on a tablet
                    |> max 74.0
                    |> min 118.0
            elif numRows = 2 then
                width * 0.172 |> max 50.0 |> min 76.0
            else
                height * 0.25 / ratio |> max 46.0 |> min 70.0
        let cardHeight = cardWidth * ratio
        let rowStep = if height >= 600.0 then 1.03 else 0.58   // overlap rows on a short screen
        let handTop =
            let handHeight =
                cardHeight * (1.0 + rowStep * float (numRows - 1))
            height - max margin (insets.Bottom - margin) - handHeight
        let raise = cardHeight * (if isCompact then 0.12 else 0.16)
        let promptHeight, promptGap =
            if isCompact && numRows = 1 then 52.0, 4.0   // not much room
            else 60.0, 8.0
        let promptTop = handTop - raise - promptGap - promptHeight
        {
            Width = width
            Height = height
            Insets = insets
            IsCompact = isCompact
            IsPanelDocked = isPanelDocked
            CardWidth = cardWidth
            CardHeight = cardHeight
            NumRows = numRows
            RowStep = rowStep
            HandTop = handTop
            Raise = raise
            PromptTop = promptTop
            PromptHeight = promptHeight
            TrickCenter =
                insets.Left + usableWidth / 2.0,
                let top =
                    getTableTop isCompact
                        + (if not isCompact then cardHeight * 0.75
                           elif numRows = 2 then 40.0
                           else 0.0)
                (top + promptTop) / 2.0
        }

    /// Center of a player's name and score, other than the user's.
    let platePosition layout seat =
        let centerX, centerY = layout.TrickCenter
        let sideY =
            if layout.IsCompact then centerY
            else centerY + layout.CardHeight * 0.55
        let sideX =
            if not layout.IsCompact then
                layout.Width * 0.14
                    |> max (margin + 1.3 * layout.CardWidth)   // room for a full hand
            elif layout.NumRows = 1 then 72.0   // name and score are side by side
            else 44.0
        match seat with
            | Seat.West -> layout.Insets.Left + sideX, sideY
            | Seat.East -> layout.Width - layout.Insets.Right - sideX, sideY
            | Seat.North when layout.IsCompact && layout.NumRows = 1 ->
                centerX, barHeight / 2.0
            | Seat.North when layout.IsCompact ->
                centerX, barHeight + 22.0
            | Seat.North ->
                centerX,
                getTableTop false + layout.CardHeight * otherScale
                    + plateGap + plateHalfHeight
            | _ -> centerX, layout.HandTop

    /// Position of a card in the user's hand.
    let private userCard layout nTop i count =

            // find row
        let row, i, count =
            if layout.NumRows = 1 then 0, i, count
            elif i < nTop then 0, i, nTop
            else 1, i - nTop, count - nTop

        let step =
            let room =
                layout.Width - layout.Insets.Left - layout.Insets.Right
                    - 2.0 * (if layout.IsPanelDocked then panelWidth else margin)
                    - layout.CardWidth
            let largest = if layout.IsCompact then 1.04 else 0.62
            min (layout.CardWidth * largest) (room / float (max 1 (count - 1)))
        fst layout.TrickCenter
            + step * (float i - float (count - 1) / 2.0),
        layout.HandTop
            + layout.CardHeight * (0.5 + layout.RowStep * float row)

    /// Position of a card in another player's hand.
    let private otherCard layout seat i count =
        let x, y = platePosition layout seat
        if layout.IsCompact then x, y   // hidden behind the player's name
        else
            let step = layout.CardWidth * 0.16
            let y =
                y - plateHalfHeight - plateGap
                    - layout.CardHeight * otherScale / 2.0
            x + step * (float i - float (count - 1) / 2.0), y

    /// Position of cards being passed: on the way from one player to the other.
    let private passPosition layout scale passer receiver =
        let isAcross = (receiver = Seat.incr 2 passer)
        let fractionX, fractionY =
            if not isAcross then 0.5, 0.5
            elif layout.IsCompact then 0.7, 0.75   // keep clear of each other and of names
            else 2.0 / 3.0, 2.0 / 3.0              // not halfway, where all the paths cross
        let handCenter seat =
            if seat = Table.user then
                fst layout.TrickCenter,
                layout.HandTop + layout.CardHeight / 2.0
            else otherCard layout seat 0 1
        let passerX, passerY = handCenter passer
        let receiverX, receiverY = handCenter receiver
        let x = passerX + fractionX * (receiverX - passerX)
        let y = passerY + fractionY * (receiverY - passerY)

            // don't cover North's name, the corner panel or the prompt
        let halfHeight = scale * layout.CardHeight / 2.0
        let top =
            if isAcross then
                snd (platePosition layout Seat.North) + plateHalfHeight + 8.0
            else
                let isInCorner =
                    not layout.IsCompact
                        && set [ passer; receiver ] = set [ Seat.North; Seat.East ]
                        && x + 0.55 * layout.CardWidth > layout.Width - cornerWidth
                if isInCorner then cornerHeight
                else getTableTop layout.IsCompact
        let bottom = layout.PromptTop - 4.0
        x, y |> max (top + halfHeight) |> min (bottom - halfHeight)

    /// Determines how to draw a card, which might be raised. The given number of cards
    /// go in the top row of the user's hand, if it has two.
    let cardBox layout nTop place isRaised =
        let hidden =
            {
                X = fst layout.TrickCenter
                Y = snd layout.TrickCenter
                Scale = otherScale
                Z = 0
                IsFaceUp = false
                IsVisible = false
            }
        match place with
            | InDeck ->
                { hidden with IsVisible = true }
            | InHand (seat, i, count) when seat = Table.user ->
                let x, y = userCard layout nTop i count
                {
                    X = x
                    Y = if isRaised then y - layout.Raise else y
                    Scale = 1.0
                    Z = 100 + i
                    IsFaceUp = true
                    IsVisible = true
                }
            | InHand (seat, i, count) ->
                let x, y = otherCard layout seat i count
                { hidden with
                    X = x
                    Y = y
                    Z = i
                    IsVisible = not layout.IsCompact }
            | OnTable (seat, order) ->
                let dx, dy =
                    match seat with
                        | Seat.West -> -0.78, 0.0
                        | Seat.North -> 0.0, -0.42
                        | Seat.East -> 0.78, 0.0
                        | _ -> 0.0, 0.42
                let scale =
                    if layout.IsCompact && layout.NumRows = 1 then 0.95 else 1.0
                let x, y = layout.TrickCenter
                {
                    X = x + dx * layout.CardWidth * scale
                    Y = y + dy * layout.CardHeight * scale
                    Scale = scale
                    Z = 50 + order
                    IsFaceUp = true
                    IsVisible = true
                }
            | Passed (passer, receiver, i) ->
                let x, y = passPosition layout hidden.Scale passer receiver
                { hidden with
                    X = x + 0.25 * float (i - 1) * layout.CardWidth
                    Y = y
                    Z = 45 + i
                    IsVisible = true }
            | Taken seat ->
                let x, y = platePosition layout seat
                { hidden with
                    X = x
                    Y = y
                    Scale = 0.35
                    IsFaceUp = true
                    Z = 40 }
