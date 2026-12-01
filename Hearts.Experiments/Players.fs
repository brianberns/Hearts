namespace Hearts.Experiments

open Hearts.Model

/// Players for experiments.
module Players =

    /// Loads an advantage model checkpoint for inference on the CPU, where tournaments run models.
    let loadModel path =
        AdvantageModel.load
            AdvantageModel.standardHiddenSize 4 TorchSharp.torch.CPU path   // as Hearts.Train builds it
