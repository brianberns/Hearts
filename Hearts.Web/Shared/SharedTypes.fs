namespace Hearts.Web

open Hearts

module Rules =

    /// Rules used by the web app.
    let web = Rules.arena

type IHeartsApi =
    {
        /// Chooses an action for the given info set.
        GetActionIndex : InformationSet -> Async<int> (*action index*)

        /// Gets the strategy for the given info set.
        GetStrategy : InformationSet -> Async<float[]> (*action probabilities*)
    }
