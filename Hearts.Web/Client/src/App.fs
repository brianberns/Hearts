namespace Hearts.Web.Client

open System

open Browser
open Browser.Types
open Elmish
open Fable.Core.JsInterop
open Feliz
open Feliz.UseElmish

open PlayingCards
open Hearts

module App =

    /// Time between plays, so that the user can follow them.
    let private playPause = 400

    /// Waits before each new attempt to reach another player.
    let private retryWaits = [ 500; 1500; 3000 ]

    /// Seed of a specific deal, if requested for testing, e.g. "?deal=123".
    let private testSeedOpt =
        URLSearchParams.Create(window.location.search).get("deal")
            |> Option.map uint64

    /// Animation speed. MUTABLE: read when needed, so that a change applies at once.
    let mutable private currentSpeed =
        try Settings.Current.AnimationSpeed
        with _ -> (Settings.create ()).AnimationSpeed

    /// Changes the animation speed.
    let private saveSpeed speed =
        currentSpeed <- speed
        try Settings.save { AnimationSpeed = speed }
        with exn -> console.warn("Can't save settings", exn.Message)

    /// State of the user's last visit, if any.
    let private getState () =
        let state =
            try PersistentState.get ()
            with exn ->
                console.warn("Can't read saved game", exn.Message)
                {
                    VersionNum = 0
                    GamesWon = Score.zero
                    GameScore = Score.zero
                    RandomState = Random().State
                    Dealer = Seat.South
                    ExchangeDirection = ExchangeDirection.Left
                    DealOpt = None
                }
        match testSeedOpt with
            | Some seed ->
                { state with
                    GamesWon = Score.zero
                    GameScore = Score.zero
                    RandomState = seed
                    Dealer = Seat.South
                    ExchangeDirection = ExchangeDirection.Left
                    DealOpt = None }
            | None -> state

    /// Keeps the given state for the user's next visit. A test deal leaves the user's own
    /// game alone.
    let private saveState state =
        if testSeedOpt.IsNone then
            try PersistentState.save state
            with exn -> console.warn("Can't save game", exn.Message)

    /// Asks the current player for an action, trying again if necessary.
    let private askPlayer step game dispatch =

        let rec ask waits =
            async {
                match! Async.Catch(WebPlayer.takeAction game) with
                    | Choice1Of2 card ->
                        return ActionChosen (step, card)
                    | Choice2Of2 exn ->
                        console.warn("Can't reach the server", exn.Message)
                        match waits with
                            | wait :: waits ->
                                do! Async.Sleep(wait : int)
                                return! ask waits
                            | [] -> return ActionFailed step
            }

        async {
            let start = DateTime.Now
            let! event = ask retryWaits
            let elapsed = int (DateTime.Now - start).TotalMilliseconds
            let pause = Pace.pause currentSpeed playPause
            if elapsed < pause then
                do! Async.Sleep(pause - elapsed)
            dispatch event
        } |> Async.StartImmediate

    /// Logs what the model would do as the user.
    let private logHint game =
        let infoSet = Game.currentInfoSet Rules.web game
        let legalActions = infoSet.LegalActions
        match OpenDeal.tryFindInevitable game.Deal with
            | Some score ->
                console.log("Inevitable:")
                for seat, points in Score.indexed score do
                    console.log($"   {Table.seatName seat}: {points} point(s)")
            | None when legalActions.Length > 1 ->
                async {
                    match! Async.Catch(Remoting.getStrategy infoSet) with
                        | Choice1Of2 strategy ->
                            console.log($"{infoSet.LegalActionType} hint:")
                            for card, prob in
                                Array.zip legalActions strategy
                                    |> Array.sortByDescending snd do
                                console.log($"   {card}: %.1f{100. * prob}%%")
                        | Choice2Of2 _ -> ()   // not important
                } |> Async.StartImmediate
            | None -> ()

    /// Carries out an effect.
    let private perform effect : Cmd<TableEvent> =
        [
            fun dispatch ->
                match effect with
                    | AskPlayer (step, game) ->
                        askPlayer step game dispatch
                    | After (delay, event) ->
                        let milliseconds =
                            match delay with
                                | Pause time -> Pace.pause currentSpeed time
                                | Exactly time -> time
                        window.setTimeout(
                            (fun () ->
                                document.body.getBoundingClientRect() |> ignore   // finish drawing the current state
                                dispatch event),
                            milliseconds) |> ignore
                    | Save state -> saveState state
                    | LogHint game -> logHint game
                    | Log message -> console.log(message)
        ]

    let private withCommands (table, effects) =
        table, effects |> List.map perform |> Cmd.batch

    /// Measures the edges of the screen that are covered by the phone. (Only CSS knows, so
    /// the style sheet gives them to the document as scroll padding.)
    let private getInsets () =
        let style = window?getComputedStyle(document.documentElement)
        let parse (str : string) =
            match Double.TryParse(str.Replace("px", "")) with
                | true, value -> value
                | _ -> 0.0
        {
            Left = parse style?scrollPaddingLeft
            Right = parse style?scrollPaddingRight
            Bottom = parse style?scrollPaddingBottom
        }

    let private getLayout () =
        Layout.create window.innerWidth window.innerHeight (getInsets ())

    [<ReactComponent>]
    let Main () =
        let table, dispatch =
            React.useElmish(
                (fun () -> getState () |> Table.create |> withCommands),
                (fun event table -> Table.update event table |> withCommands))
        let layout, setLayout = React.useState getLayout
        let speed, setSpeed = React.useState currentSpeed
        let sheetOpt, setSheet = React.useState (None : Option<Sheet>)

            // follow the size of the window, which can be wrong at first on a phone or tablet (e.g.
            // while its keyboard is still open from typing the address), and then change without
            // a resize event from the window itself
        React.useEffectOnce(fun () ->
            let viewport = window?visualViewport
            let measure () =
                let isZoomed = not (isNullOrUndefined viewport) && viewport?scale > 1.01
                if not isZoomed then setLayout (getLayout ())   // zooming in isn't a change of size
            let resize (_ : Event) =
                measure ()
                window.setTimeout(measure, 400) |> ignore       // a phone can take a moment to settle
            let targets : EventTarget list =
                if isNullOrUndefined viewport then [ window ]
                else [ window; unbox<EventTarget> viewport ]
            for target in targets do
                target.addEventListener("resize", resize)
            window.addEventListener("pageshow", resize)
            let timers =
                [ for wait in [ 0; 400; 1500 ] -> window.setTimeout(measure, wait) ]
            fun () ->
                for target in targets do
                    target.removeEventListener("resize", resize)
                window.removeEventListener("pageshow", resize)
                List.iter window.clearTimeout timers)

        let changeSpeed speed =
            saveSpeed speed
            setSpeed speed

        View.table layout speed changeSpeed sheetOpt setSheet table dispatch

    ReactDOM.createRoot(document.getElementById "app").render(Main ())
