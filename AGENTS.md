# Notes for coding agents

What an agent needs to know about this repository that `docs/README.md` doesn't say. Read the README first: it
explains the algorithm, the encoding and what each project is for. Where this file and the code disagree, the
code is right, and this file should be fixed.

## Building

- Every project builds into the shared `Artifacts\<Configuration>\` folder (`Directory.Build.props`), so a
  running program locks the DLLs that other builds need. While one runs from `Artifacts\Release`, build
  elsewhere with `-p:OutDir=<another folder>/`.
- For the same reason, every project that references TorchSharp must use the same native package
  (`TorchSharp-cuda-windows` / `-linux`). `TorchSharp-cpu` would overwrite the CUDA DLLs in `Artifacts`.
- `PlayingCards` and `Fable.Remoting.Suave` are git submodules.
- Keep every project in `Hearts.slnx`, so that a change that breaks one shows up in the solution build.
- `Hearts.Web/Client`, the web app's client, is compiled by Fable. Its `.fsproj` lists the core `Hearts` and
  `PlayingCards` files it links, in compile order, so a new or reordered core file must be mirrored there. (The client
  it replaced is in the history, up to 7ee6fcc.)
- To deploy the web app, follow "Deploying the web app" in `docs/HowTo.md`.
- In `Client`, nothing that the user sees may depend on another player's hidden cards, including which card of a
  hand moves. `Table.fs` therefore passes and plays them all from the same end of the hand.
- There is no unit test project. Check changes with Debug builds (which run the assertions), tournaments, and
  the checks described below.

## Style

F#, purely functional where practical (folds rather than mutation; local mutation for speed is marked as such).
The Killer Hearts engine is the exception: it follows its VB6 original's imperative structure, as its Rust twin
does (see Hearts Arena, below), so that they can be compared line by line.

## Rules

`Rules` (`Hearts/Rules.fs`) has three variations, in two sets:

| | `Rules.killer` | `Rules.arena` |
|---|---|---|
| What breaks hearts | a heart or the Q♠ | only a heart |
| Moon shot | the shooter may subtract 26 instead | always adds 26 to each opponent |
| Tie for low at 100 or more | every tied player wins | play continues |

`Rules.arena` is what sample generation, training and tournaments play by. It is Hearts Arena's `std-1`
(<https://hearts-arena.snowfrog.dev/guide/rules>). Under it, a moon shot can lose the game for the shooter. The web
app is the exception: it plays by `Rules.killer` (`Rules.web`, in the client), though its model was trained on
`Rules.arena`.

## Players and tournaments

- `Tournament.runSeeded` plays each deal sequence four times, with the challenger in each seat against three
  champions, and answers the challenger's game win rate, so 0.25 is even. Cycles run in parallel, and each makes
  its own two players from seeds of their own. So a tournament repeats exactly for a given seed, and a player
  need not be thread-safe, but it must keep no state across games other than its random numbers: the same
  champion plays three seats at once. Players given to `Tournament.run` must be thread-safe.
- A difference of 0.01 in win rate needs about 10,000 games to see and 40,000 to trust (±0.0045). Duplicate deals
  don't change that much unless the two players are nearly the same.
- In Debug builds, `Game.playGame` asserts that every action is legal, and calls the player on forced moves too, so
  a sampling player draws extra random numbers. Use Debug to check a new player for illegal plays, but record
  results from Release builds only.
- Use `Strategy.createPlayerSeeded` in tournaments. `Strategy.createPlayer` is thread-safe but not repeatable, for
  the web app and other one-off play.
- Any code that treats cards as equivalent must also split them at the card winning the current trick, which has
  left `UnplayedCards`: with the 6 winning, the 5 and the 7 are not equals.

## Models and TorchSharp

- Load a model with `AdvantageModel.load`. The file's `isGameLevel` tag says whether the model sees the game score;
  `AdvantageModel.pack` gives a deal-level model a score of 0-0-0-0. Loading is strict, so models from before the
  1,144-input encoding don't load. That includes the production deal-level model (540 inputs), which
  `Hearts.Experiments` plays through `Legacy.fs`.
- **TorchSharp can free temporaries during a call** (<https://github.com/dotnet/TorchSharp/issues/1583>). A tensor or
  Scalar that nothing disposes can be finalized while native code still uses it, which crashes under load, with
  heap corruption or nonsense libtorch errors. That hides in `x + y` (a temporary Scalar), `t * 2.0f`, chained
  calls, and each layer's output inside `Sequential`. In new model code, give every tensor and Scalar a name and a
  `use`, or run it in a dispose scope (scopes don't track Scalars, so those always need the name).
- Generate, Train, PlayModel and Experiments start with two calls, before anything touches TorchSharp:
  `Performance.Thread.preventOpenMPThreadExplosion`, because otherwise every thread that calls libtorch gets a
  team of OpenMP threads of its own (`torch.set_num_threads` doesn't help: it affects only the calling thread); and
  `Performance.PowerThrottling.disable`, because otherwise Windows confines a process with a minimized window to
  the efficiency cores of a hybrid CPU.
- Inference on the CPU is thread-safe and gives identical results in parallel. Tournaments run models on the CPU,
  since the GPU is no faster for them.
- `torch.manual_seed` doesn't seed dropout on the GPU: that takes `torch.cuda.manual_seed_all`, once the model is there.

## Payoffs and sample stores

- **The game-level payoff** is the change in a seat's chance of winning the game over a deal (`WinChance`), scaled by
  `PayoffScale`. Regret matching ignores the scale, but training doesn't. `AbsolutePayoffScale` brings payoffs to
  about the size of deal-level ones: unscaled, they are so small that a network learns almost nothing.
  `RelativePayoffScale` divides by how much the seat's chance typically changes over a deal at that game score:
  without it, a player far behind has almost no say in the loss, and the model gives up in games it could still
  win. Payoffs scaled this way don't sum to zero.
- **`WinChance`'s constants are fitted** to who won 100,000 games of a rescaled game-level model against itself
  (Experiments' `wdata`), looking one deal ahead with `GameScore`'s model of a deal. If that model changes much, refit
  them. `wcurve` instead fits them to `wexact`'s W, which takes deals as independent of the score. They aren't:
  players far behind shoot more, so that W underrates them.
- **The scale is baked into each store**, and nothing in its name or header records it. Don't train on stores
  generated with different payoff settings, or on both deal-level and game-level stores. Stores from before 536005e
  hold unscaled regrets, all within ±2; the tag `v1-unscaled` marks the last version that can use them.
- Losses can be compared only between runs on the same payoff scale and data. Win rates can always be.
- **`Hearts.ValidateSamples <store.bin | folder> ...`** decodes every sample into a deal state and checks it against the
  rules. It has its own description of each version of the encoding, so **a change to `Encoding.fs` needs a new
  layout in `Layout.fs`** (it warns when none matches the current encoding).

## Killer Hearts (`Hearts.Heuristic`)

- `Killer.fs` is Killer Hearts V8, the strongest heuristic player and the benchmark for model training. It is V7.2,
  the last version of the VB6 program, plus an understanding of the arena's moon rule and a readier attempt to shoot
  when behind.
- `KillerEngine/` is V7.2's engine, ported by hand. `Options` holds what V8 changes inside it; `Options.v72` is V7.2
  exactly.
- **V8 also exists in Rust**, in HeartsArenaBot's `khearts/`. Make any change to Killer.fs or KillerEngine there too,
  and run its reference test, which must agree on every pass and play.
- Experiments' `tune` compares variations of V8. Confirm a winner on a fresh seed before adopting it.

## Experiments (`Hearts.Experiments`)

`Program.fs` lists the modes and their arguments, and each mode's source file says what it measures. Delete a mode
once its question is settled. Results of past runs are in this file's history (`git show d999651:AGENTS.md`).

- **Judging a model:** use `duel` against the production model, and `benchmark` against Killer Hearts for a second
  opinion. Near production's level, the win rate against Killer doesn't rank models reliably. `duel`, `switch`,
  `dealdiag` and `scorediag` take `killer` in place of a model.
- **Judging a training change:** `trainrun` is a repeatable, shortened training run that ends with a duel; the same seed
  gives the same model. It copies Hearts.Train's loss, weights, batches and read-ahead, so mirror changes there.
- Generation and training slow down severely, with nothing reported, if the GPU's memory overflows into shared
  system memory. Keep `InferenceBatchSize` and other GPU use well within its memory.

## Hearts Arena

The model and Killer Hearts V8 play on Hearts Arena (<https://hearts-arena.snowfrog.dev>) as WebAssembly bots, whose
Rust code is in a separate repository, HeartsArenaBot, expected in a folder beside this one.

- To turn a model into a bot, build HeartsArenaBot with `HEARTS_MODEL` set to the model's `.pt` file, which embeds its
  weights in the module. That repository's README has the commands, the tests to run and the arena's limits.
- The bot ports `Encoding.fs`, `Strategy.fs` and the inferences behind an `InformationSet` (such as voids). After a
  change to any of them, port it, and run the bot's reference test, which compares the bot with this engine
  decision by decision.
- That test's generator, HeartsArenaBot's `tools/Reference`, builds against this repository.
- Never print or commit the arena key (`HEARTS_ARENA_KEY`) or model weights.
