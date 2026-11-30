namespace Hearts.Model

open System

open MathNet.Numerics.LinearAlgebra

open PlayingCards
open Hearts

module Strategy =

    /// Creates a random strategy of the given length.
    let random n =
        DenseVector.create n (1.0f / float32 n)

    /// Computes strategy from the given per-action regrets.
    /// A strategy is normalized so that its elements sum
    /// to 1.0 (to represent action probabilities).
    let private matchRegrets regrets =

            // find highest-value action
        let idx = Vector.maxIndex regrets

            // scale if possible, or choose highest-value action
        if regrets[idx] > 0.0f then
            let clamped = Vector.map (max 0.0f) regrets   // clamp negative regrets
            clamped / Vector.sum clamped
        else
            DenseVector.init regrets.Count (fun i ->
                if i = idx then 1.0f
                else 0.0f)

    /// Converts a wide vector (indexed by entire deck) to
    /// a narrow vector (indexed by legal actions).
    let private toNarrow (legalActions : _[]) (wide : Vector<_>) =
        assert(wide.Count = Card.numCards)
        legalActions
            |> Seq.map (
                Card.toIndex >> Vector.get wide)
            |> DenseVector.ofSeq

    /// Converts a narrow vector (indexed by legal actions) to
    /// a wide vector (indexed by entire deck).
    let toWide (legalActions : _[]) (narrow : Vector<float32>) =
        assert(narrow.Count = legalActions.Length)
        Seq.zip legalActions narrow
            |> Encoding.encodeCardValues
            |> DenseVector.ofArray

    /// Copies the given advantages to the CPU, answering them
    /// row after row. Waits for the model, if it's still running.
    let private getData (advantages : TorchSharp.torch.Tensor) =
        assert(int advantages.shape[1] = Model.outputSize)
        use advantages =   // avoid memory leak (https://github.com/dotnet/TorchSharp/issues/1517)
            advantages.``to``(
                TorchSharp.torch.CPU, disposeAfter=true)
        use accessor = advantages.data<float32>()
        accessor.ToArray()

    /// Gets advantages on the CPU for the given number of info sets,
    /// encoded and packed by AdvantageModel.pack. Blocks until the
    /// model is done.
    let getAdvantageData numInfoSets packedEncodings model =
        use advantages =
            AdvantageModel.getAdvantagesPacked
                numInfoSets packedEncodings model
        assert(int advantages.shape[0] = numInfoSets)
        getData advantages

    /// Computes strategies for the given info sets from their
    /// advantages, as answered by getAdvantageData.
    let fromAdvantageData (infoSets : _[]) (data : float32[]) =
        assert(data.Length = infoSets.Length * Model.outputSize)
        let nCols = Model.outputSize
        infoSets
            |> Array.Parallel.mapi (fun iRow infoSet ->
                let iStart = iRow * nCols
                data[iStart .. iStart + nCols - 1]
                    |> DenseVector.ofSeq
                    |> toNarrow infoSet.LegalActions
                    |> matchRegrets)

    /// Computes strategies for the given info sets using the
    /// given advantage model.
    let getFromAdvantage model infoSets =
        if Array.length infoSets > 0 then
            let packedEncodings =
                AdvantageModel.pack
                    (model : AdvantageModel).IsGameLevel infoSets
            getAdvantageData infoSets.Length packedEncodings model
                |> fromAdvantageData infoSets
        else Array.empty

    /// Computes strategy for the given info set using the
    /// given advantage model.
    let private getStrategy model infoSet =
        getFromAdvantage model [|infoSet|]
            |> Array.exactlyOne

    /// Creates a repeatable Hearts player using the given
    /// model and RNG.
    let private createPlayerImpl (model : AdvantageModel) rng =

        let act infoSet =
            getStrategy model infoSet
                |> Vector.sample rng
                |> Array.get infoSet.LegalActions

        { Act = act }

    /// Creates a non-repeatable, thread-safe Hearts player
    /// using the given model.
    let createPlayer model =
        let rng = Random.Shared
        createPlayerImpl model rng

    /// Creates a repeatable Hearts player using the given
    /// model and RNG seed. This player is not thread-safe.
    let createPlayerSeeded model seed =
        let rng = SplitMixRandom(seed)
        createPlayerImpl model rng
