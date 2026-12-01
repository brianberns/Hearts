/// Experiments with Hearts players.
///
///    bench <model> <games> [torch threads]
///        times the model, model at South vs three Killer, at 1, 2, 4, 8 and all cores' threads, and checks
///        that it plays the same in parallel as sequentially
///    phase0 <production model> <weakened model> <games>
///        the two models against each other and against Killer, by game wins under arena rules
///    gpu <model> <games> <rounds> [scoped]
///        rounds of tournaments on the GPU, checking for crashes, results that differ from round 1,
///        and memory growth; "scoped" puts each decision in a dispose scope
///    benchmark <model> <seed> <games>
///        the benchmark for model training: the model vs three Killer Hearts V8
///    wdata <model> <seed> <games> <output.csv>
///        whole games with the model in every seat, writing each deal's starting scores, pass direction and
///        the game's winner, the data for W (each seat's chance of winning the game from a deal's start)
///    wfit <data.csv> <output.pt> <epochs>
///        fits W to wdata's data from the four game scores, and reports its loss, calibration and some values
///    wexact <data.csv> <gamescore | empirical> [output.bin]
///        computes W exactly for independent deals (Hearts.Generate's GameScore model, or the data's own deals),
///        and reports its loss, calibration and some values on the data's games, as wfit does
///    wcurve <data.csv> <table.bin> <steps> [form ...]
///        fits closed forms (all, or power and the named ones) to wexact's table at the data's deals, and
///        scores them on the data's games, then the power form one deal ahead
///    tune <seed> <games> [variation ...]
///        variations of Killer Hearts V8 (see Tune.variations), each vs three V8
///    duplicate <seed> <games>
///        how much duplicate deals narrow a win rate's error bar: Gemini and Killer Hearts V8, each vs three
///        of the other
///    readbench <store folder> <samples>
///        how fast Hearts.Train's samples can be read and prepared: the trainer's own path stage by stage,
///        the drive's limits without the file cache, and a pipeline that reads each sample in one call and
///        unpacks its encoding on the GPU
///    readmodes <store folder> <samples>
///        the same random sample reads through handles opened in different ways (cached or not, async or
///        not, shared by threads or not), to find what limits scattered reads
///    packcheck <store folder> <samples>
///    fitcheck <store folder> <samples> <model> ...
///    scalecheck <store folder> <samples> <epochs> <scale> ...
///    genprof <deals>, inferprof <deals>
///        profile Hearts.Generate's traversal and inference steps without a model or GPU
///    genidle <model> <batches> [current | fill] [pipelined | serial]
///        where the time goes in Hearts.Generate's deal batches, with the model on the GPU
///    lambda <seed> <games>
///        tabulates the win chance a point of deal-level payoff is worth, by leader score, to choose λ
///        for a blended payoff ΔW + λ·d
///        checks AdvantageSampleStore.readPacked and unpackEncodings against readSample on the CPU, and times
///        both
module Hearts.Experiments.Program

open System
open System.Text

[<EntryPoint>]
let main argv =
    Console.OutputEncoding <- Encoding.UTF8
    match argv with
        | [| "bench"; model; games |] -> Bench.run model (int games) None; 0
        | [| "bench"; model; games; threads |] -> Bench.run model (int games) (Some (int threads)); 0
        | [| "phase0"; production; weakened; games |] -> Phase0.run production weakened (int games); 0
        | [| "wdata"; model; seed; games; output |] -> WData.run model (int seed) (int games) output; 0
        | [| "wfit"; data; output; epochs |] -> WFit.run data output (int epochs); 0
        | [| "wexact"; data; model |] -> WExact.run data model None; 0
        | [| "wexact"; data; model; output |] -> WExact.run data model (Some output); 0
        | args when args.Length >= 4 && args[0] = "wcurve" -> WCurve.run args[1] args[2] (int args[3]) (List.ofArray args[4..]); 0
        | [| "benchmark"; model; seed; games |] -> Benchmark.run model (int seed) (int games); 0
        | args when args.Length >= 3 && args[0] = "tune" -> Tune.run (int args[1]) (int args[2]) (List.ofArray args[3..]); 0
        | [| "duplicate"; seed; games |] -> Duplicate.run (int seed) (int games); 0
        | [| "readbench"; folder; samples |] -> ReadBench.run folder (int samples); 0
        | [| "readmodes"; folder; samples |] -> ReadModes.run folder (int samples); 0
        | [| "packcheck"; folder; samples |] -> PackCheck.run folder (int samples); 0
        | args when args.Length >= 4 && args[0] = "fitcheck" -> FitCheck.run args[1] (int args[2]) args[3..]; 0
        | args when args.Length >= 5 && args[0] = "scalecheck" -> ScaleCheck.run args[1] (int args[2]) (int args[3]) (args[4..] |> Array.map float32); 0
        | [| "lambda"; seed; games |] -> Lambda.run (int seed) (int games); 0
        | [| "inferprof"; deals |] -> InferProf.run (int deals); 0
        | [| "genprof"; deals |] -> GenProf.run (int deals); 0
        | [| "genidle"; model; batches |] -> GenIdle.run model (int batches) "current" "pipelined"; 0
        | [| "genidle"; model; batches; encoder; inference |] -> GenIdle.run model (int batches) encoder inference; 0
        | [| "gpu"; model; games; rounds |] -> Gpu.run model (int games) (int rounds) false; 0
        | [| "gpu"; model; games; rounds; "scoped" |] -> Gpu.run model (int games) (int rounds) true; 0
        | _ ->
            eprintfn "usage: Hearts.Experiments bench <model> <games> [torch threads] | phase0 <production model> <weakened model> <games> | gpu <model> <games> <rounds> [scoped] | benchmark <model> <seed> <games> | wdata <model> <seed> <games> <output.csv> | wfit <data.csv> <output.pt> <epochs> | wexact <data.csv> <gamescore | empirical> [output.bin] | wcurve <data.csv> <table.bin> <steps> [form ...] | tune <seed> <games> [variation ...] | duplicate <seed> <games> | readbench <store folder> <samples> | readmodes <store folder> <samples> | packcheck <store folder> <samples> | fitcheck <store folder> <samples> <model> ... | scalecheck <store folder> <samples> <epochs> <scale> ..."
            1
