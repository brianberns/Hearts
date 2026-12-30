/// Experiments with Hearts players, models and training data (see AGENTS.md for what each has found).
///
///    bench <model> <games> [torch threads]
///        times the model, model at South vs three Killer, at 1, 2, 4, 8 and all cores' threads, and checks
///        that it plays the same in parallel as sequentially
///    stress <model> <seconds> <threads> <variant>
///        calls the model on single info sets from many threads, as tournament players do (variants: full,
///        nogamelevel, float, unpack)
///    benchmark <model> <seed> <games>
///        the benchmark for model training: the model vs three Killer Hearts V8
///    duel <challenger> <champion> <seed> <games>
///        one model vs three of another, either of which may be the production model (540-flag encoding)
///    switch <behind | highest> <threshold> <low model> <high model> <champion> <seed> <games>
///        a player that uses one model below a game-score threshold and another from it up, vs three champions
///    sharpen <challenger> <champion> <seed> <games> [variation ...]
///        ways to choose from the challenger's strategy less randomly than by sampling it (see Sharpen), for
///        passes and plays, each vs three champions that sample
///    dealdiag <challenger> <champion> <seed> <deals>
///        where the challenger gains or loses points against the champion, deal by deal
///    scorediag <actor> <champion> <seed> <deals>
///        how a game-level actor responds to the game score, in one seat vs three score-blind champions
///    fromscore <model> <seed> <games> <score> <score> <score> <score>
///        each seat's chance of winning from the given game score, with the model in every seat
///    tune <seed> <games> [variation ...]
///        variations of Killer Hearts V8 (see Tune.variations), each vs three V8
///    wdata <model> <seed> <games> <output.csv>
///        whole games with the model in every seat, writing each deal's starting scores, pass direction and
///        the game's winner, the data for W (each seat's chance of winning the game from a deal's start)
///    wexact <data.csv> <gamescore | empirical> [output.bin]
///        computes W exactly for independent deals (Hearts.Generate's GameScore model, or the data's own deals),
///        and reports its loss, calibration and some values on the data's games
///    wcurve <data.csv> <table.bin> <steps> [form ...]
///        fits closed forms (all, or power and the named ones) to wexact's table at the data's deals, and
///        scores them on the data's games, then the power form one deal ahead
///    lambda <seed> <games>
///        tabulates the win chance a point of deal-level payoff is worth, by leader score, to choose λ
///        for a blended payoff ΔW + λ·d
///    packcheck <store folder> <samples>
///        checks AdvantageSampleStore.readPacked and Encoding.unpackMany against readSample on the CPU, and
///        times both
///    fitcheck <stores> <samples> <model> ...
///        how well each model fits the stores' regrets, by leader score (stores: a folder, or store files and
///        folders separated by ";")
///    scalecheck <stores> <samples> <epochs> <scale> ...
///        trains a fresh network on the GPU with the regrets evened out by game score, then multiplied by each scale
///    signalcheck <store or folder;...> <samples> [raw:]<model> ...
///        kinds of positions in which game-level models have learned nothing, from stored samples (raw: a model
///        trained on regrets that weren't rescaled)
///    trainrun <store root> <champion> <output folder> <seed> [key=value ...]
///        a repeatable training run on the GPU, then a duel against the champion (settings: data=2:5,3:6,...
///        for stores per iteration, samples, epochs, batch, lr, decay=none|cosine, dropout, hidden, layers,
///        scale, rescale, games)
///    inferprof <deals>
///        checks the encoding, packing and EncodeFill prototype, and their cost per info set, without a model
///    genidle <model> <batches> [current | fill] [pipelined | serial]
///        where the time goes in Hearts.Generate's deal batches, with the model on the GPU
module Hearts.Experiments.Program

open System
open System.Text

[<EntryPoint>]
let main argv =
    Console.OutputEncoding <- Encoding.UTF8
    Performance.PowerThrottling.disable ()
    Performance.Thread.preventOpenMPThreadExplosion ()   // before anything touches TorchSharp (see AGENTS.md)
    match argv with
        | [| "bench"; model; games |] -> Bench.run model (int games) None; 0
        | [| "bench"; model; games; threads |] -> Bench.run model (int games) (Some (int threads)); 0
        | [| "benchmark"; model; seed; games |] -> Benchmark.run model (int seed) (int games); 0
        | [| "duel"; challenger; champion; seed; games |] -> Duel.run challenger champion (int seed) (int games); 0
        | [| "switch"; measure; threshold; low; high; champion; seed; games |] -> Switch.run measure (int threshold) low high champion (int seed) (int games); 0
        | args when args.Length >= 5 && args[0] = "sharpen" -> Sharpen.run args[1] args[2] (int args[3]) (int args[4]) args[5..]; 0
        | [| "dealdiag"; challenger; champion; seed; deals |] -> DealDiag.run challenger champion (int seed) (int deals); 0
        | [| "scorediag"; actor; champion; seed; deals |] -> ScoreDiag.run actor champion (int seed) (int deals); 0
        | [| "fromscore"; model; seed; games; s0; s1; s2; s3 |] -> FromScore.run model (int seed) (int games) [| int s0; int s1; int s2; int s3 |]; 0
        | args when args.Length >= 3 && args[0] = "tune" -> Tune.run (int args[1]) (int args[2]) (List.ofArray args[3..]); 0
        | [| "wdata"; model; seed; games; output |] -> WData.run model (int seed) (int games) output; 0
        | [| "wexact"; data; model |] -> WExact.run data model None; 0
        | [| "wexact"; data; model; output |] -> WExact.run data model (Some output); 0
        | args when args.Length >= 4 && args[0] = "wcurve" -> WCurve.run args[1] args[2] (int args[3]) (List.ofArray args[4..]); 0
        | [| "lambda"; seed; games |] -> Lambda.run (int seed) (int games); 0
        | [| "packcheck"; folder; samples |] -> PackCheck.run folder (int samples); 0
        | args when args.Length >= 4 && args[0] = "fitcheck" -> FitCheck.run args[1] (int args[2]) args[3..]; 0
        | args when args.Length >= 5 && args[0] = "scalecheck" -> ScaleCheck.run args[1] (int args[2]) (int args[3]) (args[4..] |> Array.map float32); 0
        | args when args.Length >= 4 && args[0] = "signalcheck" -> SignalCheck.run args[1] (int args[2]) args[3..]; 0
        | args when args.Length >= 5 && args[0] = "trainrun" -> TrainRun.run args[1] args[2] args[3] (int args[4]) args[5..]; 0
        | [| "inferprof"; deals |] -> InferProf.run (int deals); 0
        | [| "stress"; model; seconds; threads; variant |] -> Stress.run model (int seconds) (int threads) variant; 0
        | [| "genidle"; model; batches |] -> GenIdle.run model (int batches) "current" "pipelined"; 0
        | [| "genidle"; model; batches; encoder; inference |] -> GenIdle.run model (int batches) encoder inference; 0
        | _ ->
            eprintfn "usage: Hearts.Experiments bench <model> <games> [torch threads] | benchmark <model> <seed> <games> | duel <challenger> <champion> <seed> <games> | switch <behind | highest> <threshold> <low model> <high model> <champion> <seed> <games> | sharpen <challenger> <champion> <seed> <games> [variation ...] | dealdiag <challenger> <champion> <seed> <deals> | scorediag <actor> <champion> <seed> <deals> | fromscore <model> <seed> <games> <score> <score> <score> <score> | tune <seed> <games> [variation ...] | wdata <model> <seed> <games> <output.csv> | wexact <data.csv> <gamescore | empirical> [output.bin] | wcurve <data.csv> <table.bin> <steps> [form ...] | lambda <seed> <games> | packcheck <store folder> <samples> | fitcheck <stores> <samples> <model> ... | scalecheck <stores> <samples> <epochs> <scale> ... | signalcheck <stores> <samples> [raw:]<model> ... | trainrun <store root> <champion> <output folder> <seed> [key=value ...] | inferprof <deals> | genidle <model> <batches> [current | fill] [pipelined | serial] | stress <model> <seconds> <threads> <variant>"
            1
