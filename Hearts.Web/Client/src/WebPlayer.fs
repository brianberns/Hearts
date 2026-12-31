namespace Hearts.Web.Client

open Hearts
open Hearts.Web

module Remoting =

    open Fable.Remoting.Client

    /// Prefix routes with /Hearts.
    let routeBuilder typeName methodName = 
        sprintf "/Hearts/%s/%s" typeName methodName

    /// Server API.
    let api =
        Remoting.createApi()
            |> Remoting.withRouteBuilder routeBuilder
            |> Remoting.buildProxy<IHeartsApi>

    /// Chooses an action for the given info set.
    let getActionIndex infoSet =
        async {
            match! Async.Catch(api.GetActionIndex infoSet) with
                | Choice1Of2 index -> return index
                | Choice2Of2 exn ->
                    failwith exn.Message   // is there a better way to handle this?
                    return -1
        }

    /// Gets the strategy for the given info set.
    let getStrategy infoSet =
        async {
            match! Async.Catch(api.GetStrategy infoSet) with
                | Choice1Of2 strategy -> return strategy
                | Choice2Of2 exn ->
                    failwith exn.Message   // is there a better way to handle this?
                    return Array.empty
        }

module Rules =

    /// Rules used by the web app.
    let web = Rules.killer   // maintain preferred rules, even if the client wasn't trained with them

/// Plays Hearts by calling a remote server.
module WebPlayer =

    open Hearts

    /// Takes an action in the given game.
    let takeAction game =

            // get legal actions in this situation
        let infoSet = Game.currentInfoSet Rules.web game
        let legalActions = infoSet.LegalActions

            // choose play
        match legalActions.Length with
            | 0 -> failwith "Unexpected"
            | 1 -> async { return legalActions[0] }
            | _ ->
                async {
                    let! iAction =
                        Remoting.getActionIndex infoSet
                    return legalActions[iAction]
                }
