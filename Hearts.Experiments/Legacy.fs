namespace Hearts.Experiments

open System
open System.IO

open TorchSharp
open type torch
open type torch.nn
open FSharp.Core.Operators   // reclaim "float32" and other F# operators

open Hearts
open Hearts.Model

/// The production model (AdvantageModel-i005-e027.pt) in the F# engine. It was trained on the encoding
/// before ad5bebe: 540 flags, which are the current encoding's first 536 (hand, passes, plays, current
/// trick, voids) followed by whether each seat has taken points in the deal, which is the first flag of
/// each seat's deal-score thermometer. Its network is the current one but for the input layer's size,
/// and its file has no isGameLevel tag. It ignores the game score.
module Legacy =

    /// The legacy encoding's size, and where the current encoding's deal-score thermometers start.
    let inputSize = 540
    let private dealScoreStart = 536

    /// The production model's network, with the module names its file uses.
    type LegacyModel(hiddenSize : int, numHiddenLayers : int) as this =
        inherit Model("AdvantageModel")

        let sequential =
            Sequential [|
                Linear(inputSize, hiddenSize) :> Model
                ReLU()
                Dropout(0.0)
                for _ = 1 to numHiddenLayers do
                    new SkipConnection(
                        Sequential(
                            Linear(hiddenSize, hiddenSize),
                            ReLU(),
                            Dropout(0.0)))
                Linear(hiddenSize, Model.outputSize)
            |]

        do this.RegisterComponents()

        override _.forward(input) = sequential.forward(input)

    /// Loads a legacy model for inference on the CPU.
    let load (path : string) =
        let model = new LegacyModel(AdvantageModel.standardHiddenSize, 4)
        model.load(path) |> ignore
        model.eval()
        model

    /// Encodes the given info set as the legacy model's input.
    let encode infoSet =
        let flags = Encoding.encode { infoSet with GameScore = Score.zero }
        [|
            yield! flags[0 .. dealScoreStart - 1]
            for seat = 0 to Seat.numSeats - 1 do
                flags[dealScoreStart + seat * ClosedDeal.numPointsPerDeal]   // seat has taken points
        |] |> Array.map (fun flag -> if flag then 1f else 0f)

    /// The legacy model's advantage for each card in the deck.
    let getAdvantages (model : LegacyModel) infoSet =
        use _ = torch.no_grad()
        use _ = torch.NewDisposeScope()   // keeps temporary tensors alive (TorchSharp #1583)
        use input = torch.tensor(encode infoSet, ReadOnlySpan [| 1L; int64 inputSize |])
        use output = model.forward(input)
        output.data<float32>().ToArray()

    /// Creates a repeatable player, as Strategy.createPlayerSeeded does for a current model.
    let createPlayerSeeded model (seed : uint64) =
        let rng = SplitMixRandom(seed)
        let act infoSet =
            getAdvantages model infoSet
                |> Strategy.fromAdvantageData [| infoSet |]
                |> Array.exactlyOne
                |> Vector.sample rng
                |> Array.get infoSet.LegalActions
        { Act = act }

    /// The input size, hidden size and number of hidden layers of the model in the given TorchSharp
    /// checkpoint, from the shapes of its layers' weights. (The file holds a count of tensors, then each tensor's name, element type,
    /// shape and values, with every integer in LEB128.)
    let sizesOf (path : string) =
        use reader = new BinaryReader(File.OpenRead path)
        let rec leb128 shift acc =
            let b = reader.ReadByte()
            let acc = acc ||| (int64 (b &&& 0x7Fuy) <<< shift)
            if b &&& 0x80uy = 0uy then acc else leb128 (shift + 7) acc
        let read () = leb128 0 0L
        let numTensors = read ()
        let weightShapes =
            [|
                for _ in 1L .. numTensors do
                    let name = String(reader.ReadChars(int (read ())))
                    let elementType = read ()
                    let shape = Array.init (int (read ())) (fun _ -> read ())
                    let elementSize = match elementType with 6L -> 4L | 11L -> 1L | _ -> failwith $"element type {elementType}"
                    reader.BaseStream.Seek(elementSize * Array.fold (*) 1L shape, SeekOrigin.Current) |> ignore
                    if name.EndsWith ".weight" then name, shape
            |]
        match Array.tryFind (fst >> (=) "sequential.0.weight") weightShapes with
            | Some (_, shape) -> int shape[1], int shape[0], weightShapes.Length - 2   // less the input and output layers
            | None -> failwith $"{path} has no sequential.0.weight"

    /// The input size of the model in the given checkpoint.
    let inputSizeOf path =
        let inputSize, _, _ = sizesOf path
        inputSize
