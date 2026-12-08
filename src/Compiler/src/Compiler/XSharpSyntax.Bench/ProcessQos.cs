//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.ComponentModel;
using System.Diagnostics;
using System.Globalization;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using System.Text.Json.Nodes;
using System.Threading;

namespace XSharp.Syntax.Bench
{
    /// <summary>Outcome of <see cref="ProcessQos.PinLikeCurrent"/>.</summary>
    public sealed class ChildPinResult
    {
        public ChildPinResult(long affinityMask, bool optedOut, bool exitedBeforePin)
        {
            AffinityMask = affinityMask;
            OptedOut = optedOut;
            ExitedBeforePin = exitedBeforePin;
        }

        /// <summary>The affinity mask the child has after the pin (0 when it was gone before).</summary>
        public long AffinityMask { get; }

        /// <summary>The child is opted out of EcoQoS execution-speed throttling.</summary>
        public bool OptedOut { get; }

        /// <summary>The child had already exited when the bench reached it; nothing was applied, nothing failed.</summary>
        public bool ExitedBeforePin { get; }
    }

    /// <summary>
    /// Keeps the bench and its registered children on one affinity mask and opted out of EcoQoS for the whole run. On this
    /// machine something resets the affinity of CPU-busy processes (from 0xFFFF back to 0xFFFFF) after a few minutes, so the
    /// pin at the start of a child (<see cref="ProcessQos.PinLikeCurrent"/>) is not enough for runs of 10 to 50 minutes. A
    /// background thread polls every <c>interval</c>; each correction is counted (<see cref="RepinsOf"/>, <see cref="OptOutsOf"/>).
    /// </summary>
    public sealed class AffinityGuard : IDisposable
    {
        private sealed class Watch
        {
            public Watch(Process process, string command)
            {
                Process = process;
                Command = command;
            }

            public Process Process { get; }

            public string Command { get; }

            public bool Active { get; set; } = true;

            public int Repins { get; set; }

            public int OptOuts { get; set; }
        }

        private readonly object _gate = new object();
        private readonly List<Watch> _watches = new List<Watch>();
        private readonly long _mask;
        private readonly TimeSpan _interval;
        private readonly ManualResetEvent _stop = new ManualResetEvent(false);
        private readonly Thread _thread;
        private readonly Process? _current;
        private bool _disposed;

        /// <param name="mask">The affinity mask every watched process is kept on.</param>
        /// <param name="interval">The poll interval (the bench uses 500 ms).</param>
        /// <param name="watchCurrentProcess">false: the current process is not watched (a test that guards children with another mask must not move its host).</param>
        public AffinityGuard(long mask, TimeSpan interval, bool watchCurrentProcess = true)
        {
            _mask = mask;
            _interval = interval;
            if (watchCurrentProcess)
            {
                _current = Process.GetCurrentProcess();
                _watches.Add(new Watch(_current, "bench"));
            }
            _thread = new Thread(Loop) { IsBackground = true, Name = "AffinityGuard" };
            _thread.Start();
        }

        /// <summary>Starts watching a child (call right after <see cref="ProcessQos.PinLikeCurrent"/>).</summary>
        public void Register(Process child, string command)
        {
            lock (_gate)
            {
                _watches.Add(new Watch(child, command));
            }
        }

        /// <summary>Stops watching a child (call before it is disposed); its counts stay readable.</summary>
        public void Unregister(Process child)
        {
            lock (_gate)
            {
                foreach (var watch in _watches)
                {
                    if (ReferenceEquals(watch.Process, child))
                    {
                        watch.Active = false;
                    }
                }
            }
        }

        /// <summary>Affinity corrections of a watched process (also after <see cref="Unregister"/>; 0 for an unknown one).</summary>
        public int RepinsOf(Process process) => Sum(process, w => w.Repins);

        /// <summary>EcoQoS re-opt-outs of a watched process (also after <see cref="Unregister"/>; 0 for an unknown one).</summary>
        public int OptOutsOf(Process process) => Sum(process, w => w.OptOuts);

        /// <summary>Corrections of the current process (0 when it is not watched).</summary>
        public int RepinsOfCurrent => _current == null ? 0 : RepinsOf(_current);

        /// <summary>Re-opt-outs of the current process (0 when it is not watched).</summary>
        public int OptOutsOfCurrent => _current == null ? 0 : OptOutsOf(_current);

        public void Dispose()
        {
            if (_disposed)
            {
                return;
            }
            _disposed = true;
            _stop.Set();
            _thread.Join(TimeSpan.FromSeconds(5));
            _stop.Dispose();
        }

        private int Sum(Process process, Func<Watch, int> count)
        {
            lock (_gate)
            {
                int total = 0;
                foreach (var watch in _watches)
                {
                    if (ReferenceEquals(watch.Process, process))
                    {
                        total += count(watch);
                    }
                }
                return total;
            }
        }

        private void Loop()
        {
            while (!_stop.WaitOne(_interval))
            {
                Poll();
            }
        }

        private void Poll()
        {
            lock (_gate)
            {
                foreach (var watch in _watches)
                {
                    if (!watch.Active)
                    {
                        continue;
                    }
                    try
                    {
                        var process = watch.Process;
                        // Process.ProcessorAffinity caches its value in the object until Refresh(): without it the guard
                        // reads back what it (or the start) wrote last and never sees a drift made from outside
                        process.Refresh();
                        if (process.HasExited)
                        {
                            continue;
                        }
                        if (process.ProcessorAffinity.ToInt64() != _mask)
                        {
                            process.ProcessorAffinity = (IntPtr)_mask;
                            watch.Repins++;
                        }
                        if (!ProcessQos.IsOptedOut(process) && ProcessQos.OptOut(process))
                        {
                            watch.OptOuts++;
                        }
                    }
                    catch (Exception ex) when (ex is InvalidOperationException || ex is Win32Exception || ex is NotSupportedException || ex is PlatformNotSupportedException)
                    {
                        // the process exited in the meantime, or the platform has no affinity: nothing to correct
                    }
                }
            }
        }
    }

    /// <summary>
    /// On a hybrid CPU (i7-12700) a child process does not reliably get the bench's affinity mask or the bench's
    /// opt-out of Windows power throttling (EcoQoS): Windows may run XsParserBaseline.exe on the efficiency cores, ~3x slower
    /// and bimodal. The bench therefore opts itself out, gives every baseline child its own affinity mask and the opt-out right
    /// after the start, and records both per run (results JSON: machine.process, processes[], processCheck).
    /// </summary>
    public static class ProcessQos
    {
        private const int ProcessPowerThrottling = 4;
        private const uint PowerThrottlingCurrentVersion = 1;
        private const uint PowerThrottlingExecutionSpeed = 1;

        [StructLayout(LayoutKind.Sequential)]
        private struct PowerThrottlingState
        {
            public uint Version;
            public uint ControlMask;
            public uint StateMask;
        }

        /// <summary>True when the opt-out of the current process succeeded (always false outside Windows).</summary>
        public static bool OptedOut { get; private set; }

        /// <summary>Opts the current process out of execution-speed throttling (HighQoS). Failures are ignored.</summary>
        [ModuleInitializer]
        internal static void OptOutCurrentProcess()
        {
            OptedOut = OptOut(GetCurrentProcess());
        }

        /// <summary>true when the process has the execution-speed throttling control and the throttling state is off.</summary>
        public static bool IsOptedOut(Process process)
        {
            if (!OperatingSystem.IsWindows())
            {
                return false;
            }
            try
            {
                var state = new PowerThrottlingState { Version = PowerThrottlingCurrentVersion };
                if (!GetProcessInformation(process.Handle, ProcessPowerThrottling, ref state, (uint)Marshal.SizeOf<PowerThrottlingState>()))
                {
                    return false;
                }
                return (state.ControlMask & PowerThrottlingExecutionSpeed) != 0 && (state.StateMask & PowerThrottlingExecutionSpeed) == 0;
            }
            catch (Exception ex) when (ex is InvalidOperationException || ex is Win32Exception || ex is NotSupportedException)
            {
                return false;
            }
        }

        /// <summary>
        /// Gives the child the affinity mask of the current process and opts it out of EcoQoS through its handle. A child that has
        /// already exited (short load/udc runs) is not an error: <see cref="ChildPinResult.ExitedBeforePin"/> is set.
        /// </summary>
        public static ChildPinResult PinLikeCurrent(Process child)
        {
            if (!OperatingSystem.IsWindows())
            {
                return new ChildPinResult(AffinityOf(child), false, false);
            }
            if (HasExited(child))
            {
                return new ChildPinResult(0, false, true);
            }
            bool optedOut = false;
            bool pinned = false;
            try
            {
                using var current = Process.GetCurrentProcess();
                current.Refresh();
                child.ProcessorAffinity = current.ProcessorAffinity;
                pinned = true;
                optedOut = OptOut(child.Handle);
            }
            catch (Exception ex) when (ex is InvalidOperationException || ex is Win32Exception || ex is NotSupportedException)
            {
                // the child may have exited in the meantime; decided below
            }
            if (!(pinned && optedOut) && HasExited(child))
            {
                return new ChildPinResult(0, false, true);
            }
            return new ChildPinResult(AffinityOf(child), optedOut, false);
        }

        /// <summary>
        /// Pins the current process to <paramref name="mask"/> (the bench's --affinity switch). Returns false when the mask could
        /// not be applied (not Windows, or the system refused it); the run then goes on with the mask it has.
        /// </summary>
        public static bool PinCurrent(long mask)
        {
            if (!OperatingSystem.IsWindows())
            {
                return false;
            }
            try
            {
                using var current = Process.GetCurrentProcess();
                current.ProcessorAffinity = (IntPtr)mask;
                return AffinityOf(current) == mask;
            }
            catch (Exception ex) when (ex is InvalidOperationException || ex is Win32Exception || ex is NotSupportedException)
            {
                return false;
            }
        }

        /// <summary>
        /// The mask of all processors of the system's current processor group (GetProcessAffinityMask, lpSystemAffinityMask), as
        /// a positive long (bit 63 is dropped: a mask is parsed as a positive long). Unlike <see cref="Environment.ProcessorCount"/>
        /// it does not shrink with the affinity the process was started with. When it cannot be read (not Windows, or the call
        /// fails) it is the mask of <see cref="Environment.ProcessorCount"/> processors.
        /// </summary>
        public static long SystemAffinityMask()
        {
            if (OperatingSystem.IsWindows())
            {
                try
                {
                    if (GetProcessAffinityMask(GetCurrentProcess(), out _, out var systemMask) && systemMask != UIntPtr.Zero)
                    {
                        return unchecked((long)systemMask.ToUInt64()) & long.MaxValue;
                    }
                }
                catch (Exception ex) when (ex is DllNotFoundException || ex is EntryPointNotFoundException)
                {
                    // fall back below
                }
            }
            return Environment.ProcessorCount >= 63 ? long.MaxValue : (1L << Environment.ProcessorCount) - 1;
        }

        /// <summary>{ "affinityMask": "0x...", "ecoQosOptedOut": bool } of the process.</summary>
        public static JsonObject Describe(Process process) => new JsonObject
        {
            ["affinityMask"] = FormatMask(AffinityOf(process)),
            ["ecoQosOptedOut"] = IsOptedOut(process),
        };

        /// <summary>Hex with upper-case digits and a 0x prefix.</summary>
        public static string FormatMask(long mask) => "0x" + mask.ToString("X", CultureInfo.InvariantCulture);

        /// <summary>
        /// The affinity mask the process has now (0 when it cannot be read). <see cref="Process.ProcessorAffinity"/> caches its
        /// value in the object, so this refreshes first: a change made through another object or program is seen.
        /// </summary>
        public static long AffinityOf(Process process)
        {
            try
            {
                process.Refresh();
                return process.ProcessorAffinity.ToInt64();
            }
            catch (Exception ex) when (ex is InvalidOperationException || ex is Win32Exception || ex is NotSupportedException || ex is PlatformNotSupportedException)
            {
                return 0;
            }
        }

        private static bool HasExited(Process process)
        {
            try
            {
                return process.HasExited;
            }
            catch (Exception ex) when (ex is InvalidOperationException || ex is Win32Exception)
            {
                return true;
            }
        }

        /// <summary>Opts the process out of EcoQoS through its handle; false when that failed or the process is gone.</summary>
        internal static bool OptOut(Process process)
        {
            try
            {
                return OptOut(process.Handle);
            }
            catch (Exception ex) when (ex is InvalidOperationException || ex is Win32Exception || ex is NotSupportedException)
            {
                return false;
            }
        }

        private static bool OptOut(IntPtr process)
        {
            if (!OperatingSystem.IsWindows())
            {
                return false;
            }
            try
            {
                // ControlMask = ExecutionSpeed, StateMask = 0: the system must not throttle the execution speed (HighQoS)
                var state = new PowerThrottlingState { Version = PowerThrottlingCurrentVersion, ControlMask = PowerThrottlingExecutionSpeed, StateMask = 0 };
                return SetProcessInformation(process, ProcessPowerThrottling, ref state, (uint)Marshal.SizeOf<PowerThrottlingState>());
            }
            catch (Exception ex) when (ex is DllNotFoundException || ex is EntryPointNotFoundException)
            {
                return false;
            }
        }

        [DllImport("kernel32.dll", SetLastError = true)]
        private static extern bool SetProcessInformation(IntPtr process, int informationClass, ref PowerThrottlingState information, uint size);

        [DllImport("kernel32.dll", SetLastError = true)]
        private static extern bool GetProcessInformation(IntPtr process, int informationClass, ref PowerThrottlingState information, uint size);

        [DllImport("kernel32.dll")]
        private static extern IntPtr GetCurrentProcess();

        [DllImport("kernel32.dll", SetLastError = true)]
        [return: MarshalAs(UnmanagedType.Bool)]
        private static extern bool GetProcessAffinityMask(IntPtr process, out UIntPtr processAffinityMask, out UIntPtr systemAffinityMask);
    }
}
