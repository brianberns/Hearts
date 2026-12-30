# Notes for coding agents

What an agent working in this repository needs to know that `docs/README.md` doesn't say. The README
belongs to Brian Berns, the author; this file is kept up to date by Claude, his coding agent. Where the
two disagree, the code is right, and this file should be fixed.

## Working agreements

- **Who owns what.** Brian writes the core code: `PlayingCards`, `Hearts`, `Hearts.Model`,
  `Hearts.Learn`, `Hearts.Generate`, `Hearts.Train`, `Hearts.PlayModel`, `Hearts.Web` and the README.
  Agents propose changes to these in chat rather than making them. Agents own `Hearts.Heuristic`'s
  Killer.fs and KillerEngine, `Hearts.Experiments`, `Hearts.ValidateSamples`, `SplitMixRandom`, the
  HeartsArenaBot repository (see Hearts Arena, below), and this file, and keep them building against
  Brian's changes.
- **Separate checkouts.** Brian develops in his own clone; code moves between him and an agent only
  through git. Pull before work that depends on his latest changes. Commit and push only when asked.
- **Style.** F#, written in a pure functional style where practical (folds rather than mutation).
  The Killer Hearts engine is the exception: it follows the VB6 original's imperative structure, as
  its Rust twin in HeartsArenaBot does, so the two can be compared line by line.
- **Windows.** Run Python as `py`, not `python`.
- **Everything must stay in `Hearts.slnx`**, so that a change that breaks a project shows up in the
  solution build.

## Building

- Every project builds into the shared `Artifacts\<Configuration>\` folder (`Directory.Build.props`).
  So a running program locks the DLLs that other builds need: while a long experiment runs from
  `Artifacts\Release`, build elsewhere with `-p:OutDir=<another folder>/`.
- For the same reason, every project that references TorchSharp uses the same native package
  (`TorchSharp-cuda-windows` / `-linux`). A project on `TorchSharp-cpu` would overwrite the CUDA
  libtorch DLLs in `Artifacts`.
- `Hearts.Web/Client` is compiled by Fable; its `.fsproj` lists the core `Hearts` files it links, in
  compile order, so a new or reordered core file must be mirrored there.

## Rules

`Rules` (`Hearts/Rules.fs`) has three variations, and every game is played under one of two sets:

| | `Rules.standard` | `Rules.arena` |
|---|---|---|
| What breaks hearts | a heart or the Q♠ | only a heart |
| Moon shot | the Shooter may subtract 26 instead | always adds 26 to each opponent |
| Tie for low at 100 or more | every tied player wins | play continues |

`Rules.arena` is Hearts Arena's `std-1` (<https://hearts-arena.snowfrog.dev/guide/rules>), and is what
`Tournament`, `Hearts.Generate` and the experiments use. The web app uses `Rules.standard`. Results
recorded before 2026-11-23 (commit 10f0996) used the Q♠-breaks-hearts rule even under `Rules.arena`.

## Players and tournaments

- `Tournament.runSeeded rngSeed numGames makeChampion makeChallenger` plays whole games with duplicate
  deals. Each cycle is one deal sequence played four times, with the challenger in each seat against
  three champions. It answers the challenger's game win rate (outright wins only, as the arena rates
  them), so 0.25 is even. (The README's "2v2 tournament" predates this.) Cycles run in parallel; at
  the start of each, `makeChampion` and `makeChallenger` are called with seeds of their own
  (`SplitMixRandom.GetChildSeed`, apart from the deal's stream), and the two players serve all four
  games of the cycle, the champion in three seats at once. So a tournament repeats exactly for a
  given `rngSeed`, and players need not be thread-safe, but must keep no state across games other than
  their random numbers. `Tournament.run` is the same for players that need no seed.
- `Game.playGame` asserts (in Debug builds) that every action a player returns is legal. Run a Debug
  build to check a new player for illegal plays; Release builds skip the check. Debug also calls the
  player on forced moves, to check it there too, so a sampling player draws extra random numbers: a
  Debug tournament isn't the same games as a Release one with the same seed. Record results from
  Release builds only.
- `Strategy.createPlayerSeeded model seed` samples the model's strategy with a `SplitMixRandom`: use it
  in tournaments. `Strategy.createPlayer` samples with `Random.Shared`, so it is thread-safe but not
  repeatable: for the web app and other one-off play. Sampling beat a deterministic player (the most
  probable class of equivalent cards; removed in 2463804) by about a point: 0.2610 vs 0.2363 head to
  head, on 10,000 games each.
- **Loading a model**: use `AdvantageModel.load`. Each model file carries an `isGameLevel` tag (since
  501b09c), and the load is strict, so older files don't load; they no longer fit the encoding
  anyway (ad5bebe). `getAdvantages` gives a deal-level model a game score of 0-0-0-0, so every caller
  gets that right without doing anything.
- **Model inference** on the CPU is thread-safe and gives identical results in parallel. Throughput
  stops improving at about 8 threads. The GPU also works from many threads (no crash, identical
  results), but holds about 3 GB more for the life of the process and is no faster for tournaments, so
  tournaments run models on the CPU (the trainer copies its model to the CPU to evaluate it).
- **TorchSharp temporaries can be freed mid-call** (<https://github.com/dotnet/TorchSharp/issues/1583>,
  still open in TorchSharp's main branch). A tensor or Scalar that nothing disposes can be finalized
  once its handle has been passed to native code, while libtorch still uses it. That hides in `x + y`
  (a temporary alpha Scalar), `t * 2.0f`, a chained `torch.tensor(...).reshape(...)` and each layer's
  output inside `Sequential`. Under a tournament's load (about 45 threads and frequent GCs) it crashed
  PlayModel in 26 s to 34 min, as heap corruption with no message or as nonsense libtorch errors
  ("Scalar::toFloat: Expected false to be true", "shape '[1, 1, 8]' is invalid for input of size
  52"). Since 292e4c9, inference runs in a dispose scope (`getAdvantagesPacked`), the skip connection
  adds with a static Scalar, and `unpackMany` and the trainer name their temporaries. In new model
  code, give every tensor and Scalar a name and a `use`, or run it in a dispose scope (Scalars need
  the name: scopes don't track them).
- **One OpenMP thread** (`OMP_NUM_THREADS=1`, set at the start of `main` before anything touches
  TorchSharp, by `Performance.Thread.preventOpenMPThreadExplosion`, in Generate, Train, PlayModel and
  Experiments; Train lacked it from c0580fe to c322c32). Otherwise every thread that calls libtorch on the CPU
  gets its own team of OpenMP threads, one per core: a tournament ran about 760 threads and inferred
  5× slower (2,400 against 12,800 one-row inferences a second from 48 threads, 2026-12-01).
  `torch.set_num_threads(1)` doesn't help: it sets only the calling thread's count.
- **Don't minimize a long run's window.** Windows 11 confines a process whose window is minimized to the
  efficiency cores of Brian's hybrid CPU (an i9-12900: logical processors 0–15 are performance cores,
  16–23 efficiency cores), as "EcoQoS". Hearts.Train's batches took 4.4–4.6 s minimized and 2.7–2.8 s
  from the next batch after the window was restored (2026-12-06); another window in front, or another tab
  of the same Terminal window, doesn't slow it. This was the switching between two batch speeds once put
  down to the file cache (`packcheck`, below), and likely slows Generate and PlayModel too. Since b3d63e7
  Generate, Train, PlayModel and Experiments opt out at the start of `main` with
  `Performance.PowerThrottling.disable` (`SetProcessInformation`, `ProcessPowerThrottling`, control mask
  1, state mask 0). Confirmed 2026-12-06 with Generate in a minimized Terminal window: Windows reports the
  process opted out (control 1, state 0), and it ran about 11 cores spread across both kinds (P-cores
  48–51% busy, E-cores 43–45%), where throttled Train had left the P-cores at 1–7%. A program without it
  can be excluded by an administrator with `powercfg /powerthrottling disable /path <exe>`.

## Heuristic players (`Hearts.Heuristic`)

- **Killer Hearts V8** (`Killer.fs`, module `Killer`; until 2026-11-23 `Claude.fs`) is the strongest
  heuristic player and the benchmark for model training. Killer Hearts is Gerald Berns' VB6 program,
  whose last version, V7.2, is in a separate repository (a sibling folder named `KHearts`). V8 is V7.2
  plus the arena's moon rule (it never passes or plays to Shoot when a Shoot would lose the game, and
  then breaks up its own moon: `shootLoses`, `breakMoon`) and a readier Shoot when it trails the low
  score by 10 or more (`trailingShootShift`, worth about +0.004 game win rate).
- `KillerEngine/` is V7.2's engine, ported to F# by hand. `Options` holds what V8 changes inside it
  (`NoShoot`, `ShootShift`); `Options.v72` is V7.2 exactly. The port was checked against a C# engine
  translated from the VB6 source, now retired with the rest of the old Killer Hearts tooling (C#
  engine, `KHearts.Test`, `Hearts.PlayKiller`, `Hearts.ParseKiller` and the translator; see the commit
  that removed them).
- **Hearts Arena runs the same V8 in Rust** (HeartsArenaBot's `khearts/`). After any change to
  Killer.fs or KillerEngine, make the same change there and run its reference test (below), which
  must agree on every pass and play.

## Experiments (`Hearts.Experiments`)

`Hearts.Experiments` holds measurements worth repeating; its `Program.fs` lists the modes. Modes whose
question is settled are deleted once their findings are recorded here (git history keeps their code).

Players and tournaments:

- `bench` times the model and checks that it plays the same in parallel as sequentially.
- `stress <model> <seconds> <threads> <variant>` calls the model on single info sets from many threads,
  as tournament players do, and reports inferences a second. Variants: `full` (Strategy's path),
  `nogamelevel`, `float` (no packing) and `unpack` (no model). It never reproduced the TorchSharp crash
  above (4.9 million inferences without one): the crash needs a GC inside the native call, and only a
  real tournament's allocations made that frequent. Reproduce it with a tournament instead (PlayModel
  or `benchmark`, with the workaround removed).
- `benchmark <model> <seed> <games>` runs the benchmark for model training: the model vs three Killer
  Hearts V8. It takes the production model too (through `Legacy`): 0.2683 on 2026-12-07 (20,000 games, seed
  20261125), confirming its 0.2708 in today's engine. The trainer's own 2,000-game tournaments are ±2 points:
  i006-e008 scored 0.3145 there and 0.2821 here (20,000 games, same seed as production's). The target for game-aware models is the production model's 0.2708 (40,000 games, seed
  20261125, built from bb2d763, the last commit whose encoding loads it). On 2026-11-23, before the
  arena's hearts-break rule and Killer's readier trailing Shoot, it had measured 0.3020 (10,000 games).
- `duel <challenger> <champion> <seed> <games>` plays one model against three of another, like
  `benchmark`. Either may be the production model, whose 540-flag encoding (before ad5bebe) `Legacy.fs`
  derives from the current one: its first 536 flags, then the first flag of each seat's deal-score
  thermometer (whether the seat has taken points). It checks out against the arena bot: HeartsArenaBot's
  `tools/Reference` writes production's references through `Legacy`, and the bot's reference test agrees
  on all 6,100 decisions (inputs identical, advantages within 0.00004 with f32 weights). Near
  production's level, Killer stops ranking models: i005-e013 of the second run beat Killer 0.2752 (20,000
  games) against production's 0.2708, but lost to production head to head, 0.2139 ± 0.0057 (20,000
  games, seed 20261206, 15 min with training running); duel.py agreed, 0.2143 ± 0.0061 (17,600 games,
  42 min). Choose checkpoints by duels against production, not by the benchmark. The second run's
  iterations 5 and 6 both stalled at about 0.22 against production (i006 e008–e017: 0.198–0.225),
  though i006-e008 beat i005-e017 head to head, 0.2691, and both beat Killer more often than production.
- `dealdiag <challenger> <champion> <seed> <deals>` plays each deal five times on the same cards (four
  champions; then the challenger in each seat against three) and compares the challenger's result in a
  seat with the champion's own there: points, deal-level payoff, points against the best (lowest)
  opponent, moons made and suffered, the Q♠ and hearts, by pass direction. It found why the second run
  stalls against production (2026-12-07, i006-e017 vs production, 40,000 deals, 14 min): per deal the two
  are level on points (−0.006 ± 0.027) and on deal-level payoff (−0.009 ± 0.022), but i006 is
  0.438 ± 0.027 points a deal worse against its best opponent, in every pass direction. It shoots less
  (2.91% of seat-deals against 4.68%), is shot more (15.70% against 14.03%: production shoots against it
  more often than against itself) and takes fewer small points (Q♠ 19.3% against 20.6%, hearts 2.72
  against 3.21). The deal-level payoff, the others' average less one's own, is linear in points, so it
  is indifferent to that trade: being shot (you and two others +26, the shooter 0) scores −8⅔, the same
  as a lone Q♠. But a game is won by beating the best opponent, and being shot puts you 26 behind the
  shooter. So training on the deal-level payoff can drift along a flat valley of equally paid
  strategies, and the second run drifted toward one that loses games. The game-level payoff sees it
  from the first deal: by `WinChance`, being shot costs 1.48 times a lone Q♠ (hearts spread) at 0-0-0-0
  (ΔW −0.105 against −0.071), 1.63 times at 40-40-40-40 and 1.8 times at 75; shooting is worth about
  three times being shot, as under the deal-level payoff. A blend ΔW + λ·d with λ = 0.0093 dilutes that
  ratio to about 1.22 at the start.
- `scorediag <actor> <champion> <seed> <deals>` asks how a game-level model responds to the game score.
  The actor plays one seat against three score-blind champions (deal-level, or Killer), so any change
  is the actor's doing. Each deal is played at 0-0-0-0 and at each scenario's score, on the same cards
  with the same random numbers, and each role is compared with its own seat at 0-0-0-0. The scenarios
  are: leading while a high scorer can end the game (feed it?); trailing behind a low scorer while a high
  scorer at 90, or at 98, can end it (spare it, feed the low scorer?). It reports points, the Q♠, hearts,
  moons, and which role won the trick on which the actor played the Q♠. A score-blind actor
  (production) gives exactly zero differences.
- `fromscore <model> <seed> <games> <score> <score> <score> <score>` plays whole games from the given
  score with the model in every seat, and reports each seat's chance of winning: an empirical W.
- `switch <behind | highest> <threshold> <low model> <high model> <champion> <seed> <games>` plays a challenger
  that uses the low model while its points behind the lowest score (or the highest score) are below the
  threshold and the high model otherwise, to find where the difference between two models comes from. Run
  2026-12-29 on `trainrun`'s models without and with payoff rescaling (dropout 0.1, epoch 8, against production,
  seed 20261206, 40,000 games each, ±0.004), which scored 0.1985 and 0.2158 alone: using the rescaled model only
  when more than 40 behind scored 0.2013, only when 40 or less behind 0.2100, only with the highest score under
  50 0.2080, and only with it at 50 or more 0.2075. So most of the gain from rescaling comes from positions
  still in contention, about evenly early and late in the game, and little from playing better far behind.
- `duel`, `switch`, `dealdiag` and `scorediag` take `killer` for Killer Hearts V8 in place of a model.
- `sharpen <challenger> <champion> <seed> <games> [variation ...]` compares ways to choose an action from the
  challenger's strategy, for passes and plays together or apart (`<pass rule>/<play rule>`; the rules are listed
  in `Sharpen.fs`), each against three champions that sample. Run 2026-12-24 (i007-e018, seed 20261224, 20,000
  games each, ±0.006): sampling scored 0.2768 against Killer and 0.2630 against production, and nothing beat it
  by more than the noise: not the most likely card (`argmax`, for both or either), `power=2`, `power=4` or
  `cut=0.1` (Killer only), nor the rules that group equivalent cards (`class` 0.2736 and 0.2694, `classmean`
  0.2785 and 0.2641, `classmix` 0.2742 and 0.2668, `samplemean` 0.2801 and 0.2661). The deterministic player
  removed in 2463804 lost (`class` then scored 0.2652 and 0.2458) because it grouped cards wrongly: a card played
  to the current trick has left `UnplayedCards`, so holding the 5 and 7 with the 6 winning the trick, it took them
  for equals and ducked. Any grouping of equivalent cards must also split at the card winning the current trick.
- `tune <seed> <games> [variation ...]` compares variations of Killer Hearts V8 (`Tune.variations`)
  against three V8. Confirm a winner on a fresh seed before adopting it.

A difference of 0.01 in win rate needs about 10,000 games to see, and 40,000 to trust. Duplicate deals
don't change that unless the two players are nearly the same (measured 2026-11-25: for whole games
between different players the error bar shrank by only ×0.97–1.00; for Killer V8 with a Shoot shift of
±4 against V8, by ×0.64–0.69, as good as 2.1–2.4 times the games).

W, each seat's chance of winning the game from the start of a deal (the game-level payoff):

- `wdata <model> <seed> <games> <output.csv>` plays whole games with the model in every seat and writes
  each deal's starting scores, pass direction and the game's winner. It plays in chunks of 1,000 games on
  at most one thread per core: a single parallel loop over 100,000 games grew past 14 GB in 80 minutes.
- `wexact <data.csv> <gamescore | empirical> [output.bin]` computes W exactly, for a game whose deals are
  independent draws from one distribution: Hearts.Generate's `GameScore` model, or the data's own deals.
  Every deal adds 26 or 78 points, so one pass down from the highest scores computes it, with no sampling.
  On the i005 data (2026-11-26) its validation loss was 1.03765 (`gamescore`) and 1.03772 (`empirical`),
  well calibrated (a uniform guess: 1.3863; a small network fitted to the data, since deleted: 1.0397; the
  pass direction improved that by only 0.0001). It takes 15–50 minutes; the table holds W for each sorted
  score under 100 (4,421,275 states, four float32 each).
- `wcurve <data.csv> <table.bin> <steps> [form ...]` fits closed forms to wexact's table. The best, a
  softmax of −a·sᵢ/(b + D)^c with D the leader's distance from 100 (a = 0.542, b = 13.9, c = 0.531), scored
  1.03962; the misses are at the end of the game, where a moon shot or a deal in which several players take
  no points decides it. The same form one deal ahead (the next deal's outcomes from GameScore exactly, then
  the form) scored 1.03800, close to the exact 1.03765 (2026-11-26). This is the W that Hearts.Generate uses
  for game-level payoffs (`WinChance`, with `GameScore.dealOutcomes`) since 60ea475. It reads GameScore's
  constants, so it follows any change to them; the constants in `WinChance` come from wcurve and would need
  refitting if GameScore changed much. It takes about 100 µs per game score, cached per traversal.
- `lambda <seed> <games>` tabulates the win chance a point of deal-level payoff is worth, by leader score, to
  choose λ for a blended payoff ΔW + λ·d. Run 2026-12-03 (seed 2, 5,000 games, 43,901 deal starts, 26 min):
  the slope c of ΔW on d is nearly constant, 0.0091–0.0095 a point at every leader score, so one λ ≈ 0.0093
  fits the whole game. What changes is how much of ΔW the points explain (correlation c / (RMS ΔW / RMS d)):
  0.97 with the leader under 10, 0.86 at 40–49, 0.65 at 70–79, 0.45 at 90–99. So early in a game ΔW is
  almost exactly 0.0093·d, and only the late game carries a game-level signal of its own; with λ = c the
  deal term is about half the blended payoff's variance early and 18% at 90–99. Since Hearts.Train scales
  game-level regrets ×100, a deal-level model's outputs are already about the right size (×0.93) for a
  game-level one early in a game, which suits warm-starting game-level training from a deal-level model.
  Brian set game-level work aside on 2026-12-03 to bring deal-level up to production first.

Training:

- `packcheck <store folder> <samples>` checks `AdvantageSampleStore.readPacked` and `Encoding.unpackMany`
  against `readSample`. The trainer reads samples at random from stores larger than the file cache holds
  (51 GB for iteration 5's twelve stores, against 32 GB of RAM); each read that misses the cache costs a
  4 KB read from the drive (about two reads in three in iteration 5). Batch time switching for hours between
  two speeds (2.55 s and 3.65 s on 2026-11-30), once put down to the cache, was most likely a minimized
  window (above). (A synchronous
  handle shared by all threads once capped reads at about 63,000 a second; Store.fs now keeps a handle per
  reading thread.)
- **Scaled and unscaled stores.** Since 536005e (2026-12-29) Hearts.Generate scales game-level payoffs itself
  (`PayoffScale`, with the settings `AbsolutePayoffScale`, 100, and `RelativePayoffScale`, 1), and Hearts.Train
  uses regrets as stored. Game-level stores generated before that hold bare changes in the chance of winning, and
  the current trainer would learn almost nothing from them; nothing in their name or header tells them apart, but
  their regrets are all within ±2. The experiments below recognize them by that (`PayoffScale.isScaled`) and scale
  them the same way as they read them, so they take either kind.
- `fitcheck <store folder> <samples> <model> ...` measures how well a model fits its own training samples, by
  leader score: MSE against predicting zero, correlation, and best-action hits against chance.
- `scalecheck <store folder> <samples> <epochs> <scale> ...` trains a fresh network on the GPU with regrets
  multiplied by each scale. It showed why the first game-level model learned nothing (2026-11-28): game-level
  regrets (RMS about 0.024 per output) are too small for the trainer's settings, and ×100 fixes it, as
  Hearts.Generate now does. Late-game samples dominate the loss: leaders at 80–99 are 20% of samples, 49% of MSE.
  Rerun it if the payoff's scale changes, as a blended payoff would change it. It now evens out the regrets by
  game score first. Run 2026-12-29 (10 million samples from `trainrun`'s 23 stores, 5 epochs, batches of 50,000,
  dropout 0.1): MSE against predicting zero 0.9808 at ×30, 0.9764 at ×100, 0.9733 at ×300 and 0.9727 at ×1,000;
  correlation 0.156, 0.171, 0.181 and 0.183. So 100 may be too small, or only slower at first: it takes a
  `trainrun` to tell.
- `signalcheck <stores> <samples> [raw:]<model> ...` looks for kinds of positions in which a game-level model has
  learned nothing: how well its advantages match the rescaled regrets of stored samples, and how much better its
  choice does than a random legal one (the gain), by distance behind the leader, phase of the deal and prospects for
  a moon. Use stores that the models weren't trained on; `raw:` marks a model trained without rescaling. Run
  2026-12-28 (the 8-epoch scenario without and with rescaling, 800,000 samples from iterations 6 and 7): without
  it the gain faded from 0.79 for the leader to 0.43 at 41-60 behind, 0.21 at 61-80 and 0.00 beyond 80; with it,
  0.81, 0.59, 0.44 and 0.30. The rescaled model's correlation with the regrets rises through the deal (0.06 at
  trick 1, 0.63 at tricks 12-13), so the signal doesn't fade within a deal, and a scale set once per deal is enough.
- `trainrun <store root> <champion> <output folder> <seed> [key=value ...]` is a repeatable training run, for
  finding what limits training. It copies Hearts.Train's loss, weights, batches and read-ahead (so mirror
  changes there), with a fixed seed, the same holdout for every run on the same stores, and a fixed number of
  epochs, then duels the last checkpoint against the champion (40,000 games, seed 20261206). By default it
  trains on half the stores of iteration 5's take 3 (5 + 6 + 6 + 6 from iterations 2-5, about 450 million
  samples) for 8 epochs with Hearts.Train's settings: about 4 hours at 2.0 s a batch (measured over 30
  batches, 2026-12-23). The same seed gives a byte-identical model (checked on small runs). That needs
  `torch.cuda.manual_seed_all` once the model is on the GPU: `torch.manual_seed` alone left dropout unseeded.
  "Fit" loss is on training samples with dropout off: near the holdout loss means underfitting, well below it
  means overfitting. Runs go in `Artifacts\TrainRuns` (ignored by git).
  `scale` (100) and `rescale` (1) are Hearts.Generate's absolute and relative payoff scales, applied to unscaled
  stores only; it refuses to change them for stores that are already scaled. `rescale=1` divides each regret by how
  much the seat's win chance typically changes over a deal at that game score, and `rescale=0` doesn't. The divisor
  is the same for every action at an information set, so regret matching is unaffected. Without it, seats more
  than 40 points behind are 11% of samples but 0.3% of the loss, and models give up there: the champion
  (i007 retrained at dropout 0.1, e014) in the seat at 94 (others at 1, 26 and 9) got through the next deal under 100
  35% of the time, and 72% when told the score was 0-0-0-0. Run 2026-12-28 (seed 1, dropout 0.1, 40,000 games,
  against production): 0.2158 at epoch 8 against 0.1985 without rescaling, and 0.2056 against 0.1777 at epoch 5.
  From 94 the rescaled model shot the moon 5.8% of the time against 1.8%. Losses aren't comparable between scales.
  The square root (`rescale=0.5`) scored 0.2184 in the same scenario (2026-12-29), level with 0.2158 for
  `rescale=1` (±0.004 each), which was kept as the simpler of the two.

Sample generation:

- `inferprof <deals>` checks, without a model or GPU, that `Encoding.pack` and `unpackMany` give the model
  the same inputs as `Encoding.encode`, and that `EncodeFill.encode` (a prototype that writes every part
  into one array) matches `Encoding.encode`, with and without game scores; then the bytes allocated and
  time per info set of each step. A deal-level generation batch encodes about 2.8 million info sets.
- `genidle <model> <batches> [current | fill] [pipelined | serial]` splits a real deal batch's time (model on
  the GPU) into phases, with the cores each used, GPU-busy time and GC. It holds an instrumented copy of
  `Inference.complete` and its pipeline as of 7dd48ae: refresh it when those change. Findings (2026-11-30,
  a deal-level i002 model, 25 deals a batch, chunks of 25,000, seconds per batch): the CPU, not the GPU,
  is the limit (GPU busy 35–46%), so overlapping groups of deals wouldn't pay. Before the loop `pack`
  (7dd48ae), 18.8 serial and 15.6–16.1 pipelined; with it, 16.3 and 14.3–14.9; `fill` as well, 14.5–14.7
  and 13.5–13.7. GC pauses about 5 s a batch either way, from the batch's large live tree. The pipeline
  written as an `Array.mapFold` over tasks, packing one chunk ahead (now Inference's), matched the async
  version it replaced; packing every chunk at once was slower (16.7–17.3 s). An F# `task { }` runs its body
  synchronously until its first `let!`, so background work needs `Task.Run`.
- Generation on the GPU slows about 3× if the GPU's memory overflows into shared system memory (Windows'
  sysmem fallback), with nothing reported: this happened on 2026-11-29 with chunks of 50,000 while other
  apps used the GPU. Chunks of 25,000 use about 2 GB.

## Validating sample stores (`Hearts.ValidateSamples`)

`Hearts.ValidateSamples <store.bin | folder> ...` checks Hearts.Generate's `AdvantageSamples-*.bin`
stores. It reads them with its own description of each version of the encoding (`Layout.fs`: the 540
inputs before ad5bebe and the 1,144 since), not with `AdvantageSampleStore`, then cross-checks a few
samples against that reader. Beyond the header, file name (iteration, payoff level) and truncation, it
decodes every sample into a deal state and checks it against the rules: cards in one place each, hand
and trick sizes, passes, voids, deal and game scores, regrets only for legal actions and not all of
one sign, and regrets within the payoff level's range (±52 for a deal, ±2 for an unscaled game, ±24,250 for a scaled one). A game-level
store must also have game scores other than 0-0-0-0, and a deal-level store must have none: a deal-level
player ignores the game score, so its samples, and its inputs in play, always encode it as 0-0-0-0. The
report says which payoff level the regrets look like: deal-level regrets are in points (typically about
3, most beyond ±2), unscaled game-level regrets are in chances of winning (all within ±2, typically well under
0.5), and scaled ones (since 536005e) are typically about 2. It warns when that disagrees with the name, and
about unscaled game-level stores, which the current trainer can't use; it can't tell a deal-level store named
as a game-level one by its regrets any more, only by its game scores. At iteration 1, with no model, the strategy is uniform
random, so every sample's regrets sum to zero. Before 1c7e20b (2026-03-17), iteration 1 followed the
heuristic player instead: regret against the one card it chose, so many of those regrets were zero and
went unstored. **A change to `Encoding.fs` needs a new layout in `Layout.fs`**; the program warns when
the current encoding matches none. About 115,000 samples a second.

## Hearts Arena

The model and Killer Hearts V8 play on Hearts Arena (<https://hearts-arena.snowfrog.dev>), whose games
are public. The bots live in a separate repository, `HeartsArenaBot`, next to this one:

- the model bot (Rust) at its root, with `tools/Reference`, which plays deals of `Rules.arena` with the
  model in the F# engine and writes its decisions for the bot's differential test (`tests/reference.rs`:
  the inputs must match exactly). The bot follows the F# engine's inferences under the arena's rules,
  such as the voids revealed by leading a heart before hearts are broken, even after the Q♠;
- the Killer Hearts V8 bot in `khearts/`: Rust first generated from the VB6 source, plus `v8.rs`. Its
  `tools/Reference` plays whole arena games with Killer.fs and writes one seat's view as the arena would
  send it; `tests/reference.rs` replays them through the bot and must agree on every pass and play;
- `scripts/local-games.sh`, which plays whole games on the arena's own runner through WSL (the kit lives
  at `~/hearts-arena/hearts-arena-kit` in WSL);
- `scripts/duel.py`, which plays two modules against each other on that runner with duplicate deals
  (the challenger in each seat against three champions, like `Tournament.runSeeded`) and answers the
  challenger's win rate. Each module carries its own encoding, so it compares models whose encodings
  differ, such as a current model against production, but at about 400 model games a minute;
  Experiments' `duel` does the same in the F# engine about three times as fast. The bot plays the
  production model's 540-flag encoding or the current 1,144 flags, chosen by the checkpoint's input size,
  and only deal-level models (it encodes no game score). The runner once aborted (signal 6, no message)
  after 17,600 games; replayed alone, the same game finished normally.

Never print or commit the arena key (`HEARTS_ARENA_KEY`), or model weights (`weights/` is ignored).
Since 2026-11-24 the arena runs the production model (`AdvantageModel-i005-e027.pt`) as Deep-CFR; the
weakened model it ran before (`AdvantageModel-i003-e024.pt`) is retired. The arena's ratings carry a
margin: two bots whose ranges don't overlap are in that order at least 95% of the time
(<https://hearts-arena.snowfrog.dev/guide/ratings>).
