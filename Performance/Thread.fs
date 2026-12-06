namespace Performance

open System

module Thread =

    /// Performance optimization to avoid thread explosion.
    let preventOpenMPThreadExplosion () =
        Environment.SetEnvironmentVariable("OMP_NUM_THREADS", "1")
