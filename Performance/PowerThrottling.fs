namespace Performance

open System
open System.Runtime.InteropServices

module PowerThrottling =

    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type private State =
        val mutable Version : uint32
        val mutable ControlMask : uint32
        val mutable StateMask : uint32

    [<DllImport("kernel32.dll")>]
    extern bool private SetProcessInformation(
        nativeint hProcess, int infoClass, State& info, uint32 size)

    /// Keeps Windows from confining this process to efficiency
    /// cores when its window is minimized or in the background
    /// ("EcoQoS"), which slows it ~1.6x.
    let disable () =
        if OperatingSystem.IsWindows() then
            let mutable state =
                State(
                    Version = 1u,       // PROCESS_POWER_THROTTLING_CURRENT_VERSION
                    ControlMask = 1u,   // PROCESS_POWER_THROTTLING_EXECUTION_SPEED
                    StateMask = 0u)     // ... turned off
            SetProcessInformation(
                -1n,                    // current process
                4,                      // ProcessPowerThrottling
                &state,
                uint32 sizeof<State>)
                |> ignore
