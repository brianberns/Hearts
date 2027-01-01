## Running

Model training:

1. Generate training data by running `Hearts.Generate`. This will take several hours to complete, and the generated samples will be saved in the `./Models` directory. You can track progress via the TensorBoard directory, `./runs`. E.g. `tensorboard --bind_all --logdir ./Artifacts/Release/runs`.
2. Use the generated data to train a model by running `Hearts.Train`. This will take several more hours to complete, and the model will be saved in the `./Models` directory. You can continue to track progress via TensorBoard.
3. Use the model to generate more training data by running `Hearts.Generate AdvantageSamples-i001.pt`, and then train another model by running `Hearts.Train` again. Iterate as many times as desired.

Web app:

1. Build the web server, `Hearts.Web.Server`.
2. Copy a trained model to the web server's runtime directory and rename it to `AdvantageModel.pt`.
3. Start the web server by building and running `Hearts.Web.Harness`.
4. In the `Hearts.Web/Client` directory, start the client via `npm install` followed by `npm start`.
5. Browse to [`http://localhost:8082/`](http://localhost:8082/) to play the game.

You can also play the game online [on my website](https://www.bernsrite.com/Hearts/).

## Deploying the web app

The web app is a [Suave](https://suave.io/) web part, `Hearts.Web.Server.dll`, that a separate host program loads (via `Suave.Dynamic`) and serves at `/Hearts`. It expects to find these in its own folder:

| | |
|---|---|
| `Hearts.Web.Server.dll` and the other files from its build | the server |
| `AdvantageModel.pt` | the trained model |
| `public/` | the built client |

Requirements: the .NET 10 SDK and Node.js.

1. Clone the repository with its submodules:

       git clone --recurse-submodules https://github.com/brianberns/Hearts.git

2. Build the server. The output is in `Hearts.Web/Server/bin/Release/net10.0`:

       dotnet build Hearts.Web/Server/Hearts.Web.Server.fsproj -c Release

3. Build the client. The output is in `Hearts.Web/Client/dist`. (`Hearts.Web/Client/public` contains only source files, so don't deploy that.)

       cd Hearts.Web/Client
       npm install
       npm run build

4. Create a folder named `public` in the server's output folder, and copy the *contents* of `dist` into it, so that `public/index.html` exists.
5. Copy the trained model into the server's output folder as `AdvantageModel.pt`. Models aren't in the repository. The server and its model must be deployed together, because the server can load only models that were trained with its version of the input encoding (`Hearts.Model/Encoding.fs`).
6. Test the result locally (see below).
7. Back up the live folder. Then stop the host, replace the folder's contents with the server's output folder, and start the host again. Remove the old files rather than copying over them, so that none are left behind in `public`.
8. Play a few tricks on the live site. If the cards appear but the opponents never play, the problem is in the server or its model, rather than the client.

The server's output deliberately omits `Suave`, `TorchSharp` (including its native libraries) and `FSharp.Core`, which the host must supply. Check that the host's versions match the ones in `Hearts.Web.Server.fsproj` and `Hearts.Web/Directory.Build.props`, and update the host first if they don't. `Hearts.Web.Harness` is a minimal example of such a host.

To test locally, build the harness, and point it at the Release build of the server by changing `Debug` to `Release` in the copy of `WebParts.toml` in its output folder. Then start it from that folder, since its paths are relative, and browse to [`http://localhost:5000/Hearts/`](http://localhost:5000/Hearts/):

    dotnet build Hearts.Web/Harness/Hearts.Web.Harness.fsproj -c Release
    cd Hearts.Web/Harness/bin/Release/net10.0
    dotnet Hearts.Web.Harness.dll

Games in progress are stored in the player's browser, so they survive a deployment.

## Linux

Install .NET:

    > sudo add-apt-repository ppa:dotnet/backports
    > sudo apt-get update && sudo apt-get install -y dotnet-sdk-10.0

Clone repositories:

    > git clone --recurse-submodules https://github.com/brianberns/Hearts.git

Build and run:

    > cd ./Hearts.Generate
    > dotnet run --configuration Release

TensorBoard:

    > apt install python3.10-venv (if necessary)
    > python3 -m venv venv
    > source venv/bin/activate
    > pip install tensorboard
    > tensorboard --bind_all --logdir ./artifacts/Release/runs/

## Windows

TensorBoard:

    > cd .\source\repos\Hearts\
    > py -m venv .\venv
    > pip install tensorboard
    > .\venv\Scripts\activate
    > tensorboard --logdir .\artifacts\Release\runs
