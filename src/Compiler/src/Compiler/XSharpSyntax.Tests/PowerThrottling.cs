//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Opts the test process out of Windows power throttling (EcoQoS). On a hybrid CPU (i7-12700) Windows sometimes ran
    /// the test host on the efficiency cores only: the stress test then took ~210 s instead of ~69 s, with no other load
    /// (report 2, follow-up 4). Without throttling the test times are comparable between runs.
    /// </summary>
    internal static class PowerThrottling
    {
        private const int ProcessPowerThrottling = 4;
        private const uint PowerThrottlingCurrentVersion = 1;
        private const uint PowerThrottlingExecutionSpeed = 1;

        [StructLayout(LayoutKind.Sequential)]
        internal struct PowerThrottlingState
        {
            public uint Version;
            public uint ControlMask;
            public uint StateMask;
        }

        /// <summary>True when the opt-out succeeded (always false outside Windows).</summary>
        public static bool OptedOut { get; private set; }

        /// <summary>
        /// True when the system reports the power throttling state of a process. Windows Server 2022 (the build server)
        /// accepts the opt-out but does not report it: GetProcessInformation(ProcessPowerThrottling) fails before Windows 11
        /// (build 22000). From build 22000 on this is true even when the query fails, so that a failure there is seen.
        /// </summary>
        public static bool CanQuery
        {
            get
            {
                if (!OperatingSystem.IsWindows())
                {
                    return false;
                }
                if (Environment.OSVersion.Version.Build >= 22000)
                {
                    return true;
                }
                var state = new PowerThrottlingState { Version = PowerThrottlingCurrentVersion };
                return GetProcessInformation(GetCurrentProcess(), ProcessPowerThrottling, ref state, (uint)Marshal.SizeOf<PowerThrottlingState>());
            }
        }

        [ModuleInitializer]
        internal static void OptOut()
        {
            if (!OperatingSystem.IsWindows())
            {
                return;
            }
            // ControlMask = ExecutionSpeed, StateMask = 0: the system must not throttle the execution speed (HighQoS)
            var state = new PowerThrottlingState { Version = PowerThrottlingCurrentVersion, ControlMask = PowerThrottlingExecutionSpeed, StateMask = 0 };
            OptedOut = SetProcessInformation(GetCurrentProcess(), ProcessPowerThrottling, ref state, (uint)Marshal.SizeOf<PowerThrottlingState>());
        }

        [DllImport("kernel32.dll", SetLastError = true)]
        private static extern bool SetProcessInformation(IntPtr process, int informationClass, ref PowerThrottlingState information, uint size);

        [DllImport("kernel32.dll", SetLastError = true)]
        internal static extern bool GetProcessInformation(IntPtr process, int informationClass, ref PowerThrottlingState information, uint size);

        [DllImport("kernel32.dll")]
        internal static extern IntPtr GetCurrentProcess();
    }

    public class PowerThrottlingTests
    {
        [Fact]
        public void TestProcess_IsOptedOutOfExecutionSpeedThrottling()
        {
            if (!OperatingSystem.IsWindows())
            {
                return;
            }
            Assert.True(PowerThrottling.OptedOut, "SetProcessInformation(ProcessPowerThrottling) failed");
            if (!PowerThrottling.CanQuery)
            {
                return;
            }
            var state = new PowerThrottling.PowerThrottlingState { Version = 1 };
            Assert.True(PowerThrottling.GetProcessInformation(PowerThrottling.GetCurrentProcess(), 4, ref state, (uint)Marshal.SizeOf<PowerThrottling.PowerThrottlingState>()));
            Assert.Equal(1u, state.ControlMask & 1u);
            Assert.Equal(0u, state.StateMask & 1u);
        }
    }
}
