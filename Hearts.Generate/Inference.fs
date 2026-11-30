namespace Hearts.Generate

open Hearts
open Hearts.Model

module Array =

    module Parallel =

        /// Maps the given arrays using the given function .
        let map2 mapping array1 array2 =
            Array.zip array1 array2
                |> Array.Parallel.map (fun (val1, val2) ->
                    mapping val1 val2)

/// Multi-threaded inference in the traversal of a batch of deals.
/// Rather than infer each node in the tree one at a time, we batch
/// nodes together with continuations.
module Inference =

    /// Gets strategies for the given chunks of info sets, overlapping
    /// the GPU's work on each chunk with the CPU's work on its
    /// neighbors: while the GPU runs a chunk, the CPU encodes the
    /// next one and computes strategies for the previous one.
    let private pipeline (model : AdvantageModel) chunks =

        let isGameLevel = model.IsGameLevel   // read once: reading it waits for the GPU
        let pack = AdvantageModel.pack isGameLevel

            // runs the current chunk, whose encoding is ready, on the GPU
        let rec loop (chunk : _[], packed) rest finishing =
            async {
                    // start encoding the next chunk, if any
                let! nextChild =
                    async {
                        return rest
                            |> List.tryHead
                            |> Option.map (fun next -> next, pack next)
                    } |> Async.StartChild

                    // run the current chunk on the GPU, then start finishing it
                let data =
                    Strategy.getAdvantageData
                        chunk.Length packed model   // blocks until the GPU is done
                let! finish =
                    async { return Strategy.fromAdvantageData chunk data }
                        |> Async.StartChild
                let finishing = finish :: finishing

                    // process next chunk, if any
                match! nextChild with
                    | Some next ->
                        return! loop next (List.tail rest) finishing
                    | None ->
                        let! results =
                            finishing |> List.rev |> Async.Sequential
                        return Array.concat results
            }

            // process all chunks in order
        match Seq.toList chunks with
            | first :: rest ->
                loop (first, pack first) rest []
                    |> Async.RunSynchronously
            | [] -> Array.empty

    /// Gets strategies for the given batch of info sets.
    let private getStrategies chunkSize infoSets modelOpt =
        match modelOpt with

                // batch inference
            | Some (model : AdvantageModel) ->
                infoSets
                    |> Array.chunkBySize chunkSize
                    |> pipeline model

                // no model yet, random strategies
            | None ->
                infoSets
                    |> Array.map (fun infoSet ->
                        Strategy.random infoSet.LegalActions.Length)

    /// Replaces items in the given arrays.
    let private replace chooser fromItems (toItems : _[]) =
        let result, n =
            (0, fromItems)
                ||> Array.mapFold (
                    Array.mapFold (fun i fromItem ->
                        match chooser fromItem with
                            | Some toItem -> toItem, i
                            | None ->
                                toItems[i], i + 1))
        assert(n = toItems.Length)
        result

    /// Replaces all GetStragey nodes in a level.
    let private replaceGetStrategy chunkSize modelOpt nodeArrays =

            // create non-GS nodes from GS nodes in one batch
        let batch =
            let infoSets, conts =
                nodeArrays
                    |> Seq.concat
                    |> Seq.choose (function
                        | GetStrategy gs ->
                            Some (gs.InformationSet, gs.Continuation)
                        | _ -> None)
                    |> Seq.toArray
                    |> Array.unzip
            (getStrategies chunkSize infoSets modelOpt, conts)
                ||> Array.Parallel.map2 (|>)
        assert(batch |> Seq.forall (_.IsGetStrategy >> not))

            // replace GS nodes in the correct order
        (nodeArrays, batch)
            ||> replace (function
                | GetStrategy _ -> None
                | node -> Some node)

    /// Extracts details from the given complete node.
    let private getComp = function
        | Complete comp -> comp
        | _ -> failwith "Unexpected"

    /// Recursively drives the given nodes to completion.
    let complete chunkSize modelOpt (nodes : Node[]) =

        let rec loop depth nodeArrays =
            if Array.isEmpty nodeArrays then
                Array.empty
            else
                    // replace initial nodes
                let nonInitialArrays =
                    replaceGetStrategy chunkSize modelOpt nodeArrays

                    // drive children of in-progress nodes to completion
                let comps =
                    let childArrays, conts =
                        nonInitialArrays
                            |> Seq.concat
                            |> Seq.choose (function
                                | GetStrategy _ -> failwith "Unexpected"
                                | GetUtility gu ->
                                    Some (gu.Children, gu.Continuation)
                                | _ -> None)
                            |> Seq.toArray
                            |> Array.unzip
                    let comps =
                        loop (depth + 1) childArrays
                            |> Array.map (Array.map getComp)
                    (comps, conts)
                        ||> Array.Parallel.map2 (|>)

                    // replace in-progress nodes
                (nonInitialArrays, comps)
                    ||> replace (function
                        | GetStrategy _ -> failwith "Unexpected"
                        | GetUtility _ -> None
                        | Complete _ as node -> Some node)

        loop 0 [| nodes |]
            |> Array.exactlyOne
            |> Array.collect (getComp >> _.Samples)
