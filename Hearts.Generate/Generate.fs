namespace Hearts.Generate

open System
open System.Diagnostics
open System.IO
open System.Runtime
open System.Text

open PlayingCards

open Hearts
open Hearts.Learn
open Hearts.Model

module Generate =

    /// Creates a deal for the given index.
    let private createDeal rng iDeal =
        let dealer =
            enum<Seat> (iDeal % Seat.numSeats)
        let dir =
            enum<ExchangeDirection>
                (iDeal % ExchangeDirection.numDirections)
        let deck = Deck.shuffle rng
        OpenDeal.fromDeck dealer dir deck

    /// Generates an infinite sequence of game states with rotating
    /// dealers and exchange directions. Each game state has a
    /// current deal, so this is best thought of as a sequence of
    /// deals within and across games.
    let private generateGames rules rng =
        Seq.initInfinite (fun _ ->
            GameScore.generate rules rng)   // infinite sequence of game scores
            |> Seq.collect (
                Seq.mapi (fun iDeal score ->
                    let deal = createDeal rng iDeal
                    Game.create deal score))

    /// Plays the current deal in the given games in parallel.
    let private playDeals settings state games =
        games
            |> Array.Parallel.map (fun game ->
                Traverse.traverse settings state (Random()) game)   // give each deal its own RNG

    /// Generates training data for the given iteration.
    let private generateSamples settings state =

        /// TensorBoard logging.
        let log value step =
            settings.Writer.add_scalar(
                $"advantage samples/iter%03d{state.SampleStore.Iteration}",
                value, step)

            // start TensorBoard y-axis at 0
        log 0f 0

            // divide deals for this iteration into batches,
            // including possible runt batch at the end
        let dealBatches =
            let rng = Random()
            generateGames settings.Rules rng
                |> Seq.take settings.NumDealsPerIteration
                |> Seq.chunkBySize settings.DealBatchSize

            // generate samples for each batch
        Array.sum [|
            for iBatch, games in Seq.indexed dealBatches do

                    // generate samples
                let samples =
                    playDeals settings state games
                        |> Inference.complete
                            settings.InferenceBatchSize
                            state.AdvantageModelOpt

                    // save samples
                AdvantageSampleStore.appendSamples
                    samples state.SampleStore
                let nDeals = games.Length                        // each game state has one current deal
                log
                    (float32 samples.Length / float32 nDeals)    // average number of generated samples per deal in this batch
                    (iBatch * settings.DealBatchSize + nDeals)   // total number of deals so far

                samples.Length
        |]

    /// Generates samples for the given iteration using the given
    /// advantage model.
    let generate settings advModelPathOpt iteration =

            // initialize advantage model, if specified
        let advModelOpt =
            advModelPathOpt
                |> Option.map (fun modelPath ->
                    if settings.Verbose then
                        printfn $"Loading model from {modelPath}"
                    let model =
                        AdvantageModel.load
                            settings.HiddenSize
                            settings.NumHiddenLayers
                            settings.Device
                            modelPath
                    if model.IsGameLevel && not settings.GameLevelPayoff then
                        failwith "Invalid model level"
                    else model)   // a deal-level model can warm-start game-level samples

            // initialize state
        use state =
            let unique =
                let timespan = DateTime.Now - DateTime.Today
                int timespan.TotalSeconds
            let path =
                let level =
                    if settings.GameLevelPayoff then "Game"
                    else "Deal"
                Path.Combine(
                    settings.ModelDirPath,
                    $"AdvantageSamples-{level}-i%03d{iteration}-%05d{unique}.bin")
            if settings.Verbose then
                printfn $"Creating sample store: {path}"
            path
                |> AdvantageSampleStore.create iteration
                |> AdvantageState.create advModelOpt

            // generate samples
        let stopwatch = Stopwatch.StartNew()
        let numSamples = generateSamples settings state
        if settings.Verbose then
            printfn $"{numSamples} samples generated in {stopwatch.Elapsed}"
