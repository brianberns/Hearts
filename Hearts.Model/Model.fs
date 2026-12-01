namespace Hearts.Model

open System

open TorchSharp
open type torch
open type torch.nn
open FSharp.Core.Operators   // reclaim "float32" and other F# operators

open PlayingCards
open Hearts

/// Neural network that maps an input tensor to an output
/// tensor.
type Model = Module<Tensor, Tensor>

module Model =

    /// Size of neural network input.
    let inputSize = Encoding.encodedLength

    /// Size of neural network output.
    let outputSize = Card.numCards

/// Skip connection module.
type SkipConnection(inner : Model) as this =
    inherit Model($"{inner.GetName()}Skip")

    /// Multiplier for the input, created once.
    static let one = (1.0f).ToScalar()

    do this.register_module("inner", inner)

    override _.forward(input) =
        use x = input --> inner
        x.add(input, one)   // instead of `x + input`, see https://github.com/dotnet/TorchSharp/issues/1583

/// Model used for learning advantages.
type AdvantageModel(
    isGameLevel : bool,
    hiddenSize : int,
    numHiddenLayers : int,
    dropoutRate : float,
    device : torch.Device) as this =
    inherit Model("AdvantageModel")

    /// Skip connection DSL support.
    let SkipConnection(inner) = new SkipConnection(inner)

    let sequential =
        Sequential [|

                // input layer
            Linear(
                Model.inputSize,
                hiddenSize) :> Model
            ReLU()
            Dropout(dropoutRate)

                // hidden layers
            for _ = 1 to numHiddenLayers do
                SkipConnection(
                    Sequential(
                        Linear(
                            hiddenSize,
                            hiddenSize),
                        ReLU(),
                        Dropout(dropoutRate)))

                // output layer
            Linear(
                hiddenSize,
                Model.outputSize)
        |]

    do
        this.RegisterComponents()
        this.register_buffer("isGameLevel", tensor(isGameLevel))   // metadata
        this.``to``(device) |> ignore

    /// Device on which this model is stored.
    member _.Device = device

    /// Indicates whether this model was trained on game-level
    /// payoffs
    member _.IsGameLevel =
        this.get_buffer("isGameLevel").item<bool>()

    /// Applies the given input to this model.
    override _.forward(input) = 
        sequential.forward(input)

module AdvantageModel =

    /// Standard hidden size.
    let standardHiddenSize = 1080   // inherited from original deal-level model

    /// Loads a model for inference.
    let load hiddenSize numHiddenLayers device (path : string) =
        let model =
            new AdvantageModel(
                false,   // will be set correctly below
                hiddenSize,
                numHiddenLayers,
                0.0,
                device)
        model.load(path) |> ignore
        model.eval()
        model

    /// Encodes and packs the given info sets for a model of the
    /// given payoff level, on the CPU.
    let pack isGameLevel infoSets =
        infoSets
            |> Array.Parallel.map (fun infoSet ->
                let infoSet =
                    if isGameLevel then infoSet
                    else { infoSet with GameScore = Score.zero }   // deal-level player doesn't see actual game score
                infoSet |> Encoding.encode |> Encoding.pack)
            |> Array.concat

    /// Gets advantages for the given packed info sets from the
    /// given model, which might be on the GPU.
    let getAdvantagesPacked
        numInfoSets (packedEncodings : byte[]) (model : AdvantageModel) =
        assert(not model.training)

        use _ = torch.no_grad()
        use _ = torch.NewDisposeScope()   // keeps temporary tensors alive until done, then frees them (see https://github.com/dotnet/TorchSharp/issues/1583)

            // move packed encodings to the model's device, unpack them there, and invoke model
        use packedInput =
            tensor(
                packedEncodings,
                ReadOnlySpan [|
                    int64 numInfoSets
                    int64 Encoding.packedSize
                |],
                device = model.Device)
        use input = Encoding.unpackMany packedInput
        (input --> model)
            .MoveToOuterDisposeScope()

    /// Gets advantages for the given info sets.
    let getAdvantages (infoSets : _[]) (model : AdvantageModel) =
        let packedEncodings = pack model.IsGameLevel infoSets
        getAdvantagesPacked infoSets.Length packedEncodings model
