//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Diagnostics;
using XSharp.Syntax.Bench;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>The bench opts itself and its XsParserBaseline child out of EcoQoS and gives the child its own affinity mask.</summary>
    [Collection(nameof(MeasurementsCollection))]
    public class ProcessQosTests
    {
        [Fact]
        public void CurrentProcess_IsOptedOut()
        {
            if (!PowerThrottling.CanQuery)
            {
                return;
            }
            Assert.True(ProcessQos.IsOptedOut(Process.GetCurrentProcess()));
        }

        [Fact]
        public void PinLikeCurrent_SetsMaskAndOptOut()
        {
            if (!OperatingSystem.IsWindows())
            {
                return;
            }
            var psi = new ProcessStartInfo("ping", "-n 4 127.0.0.1")
            {
                UseShellExecute = false,
                CreateNoWindow = true,
                RedirectStandardOutput = true,
            };
            var hostMask = Process.GetCurrentProcess().ProcessorAffinity;
            // a mask narrower than the host's (its lowest CPU): a child inherits the host's mask, so without this the
            // affinity asserts below would pass even if PinLikeCurrent never set it
            var narrowMask = (IntPtr)(hostMask.ToInt64() & -hostMask.ToInt64());
            if (narrowMask == hostMask)
            {
                return; // single-CPU host: no narrower mask exists
            }
            using var child = Process.Start(psi)!;
            try
            {
                child.ProcessorAffinity = narrowMask;
                Assert.Equal(narrowMask, child.ProcessorAffinity);

                var result = ProcessQos.PinLikeCurrent(child);

                Assert.False(result.ExitedBeforePin);
                Assert.True(result.OptedOut);
                Assert.Equal((long)Process.GetCurrentProcess().ProcessorAffinity, result.AffinityMask);
                Assert.Equal(Process.GetCurrentProcess().ProcessorAffinity, child.ProcessorAffinity);
                if (PowerThrottling.CanQuery)
                {
                    Assert.True(ProcessQos.IsOptedOut(child));
                }
            }
            finally
            {
                if (!child.HasExited)
                {
                    child.Kill();
                }
            }
        }

        /// <summary>A child that is gone before the bench reaches it must not make the run fail.</summary>
        [Fact]
        public void PinLikeCurrent_ExitedChild_DoesNotThrow()
        {
            if (!OperatingSystem.IsWindows())
            {
                return;
            }
            var psi = new ProcessStartInfo("cmd", "/c exit 0")
            {
                UseShellExecute = false,
                CreateNoWindow = true,
            };
            using var child = Process.Start(psi)!;
            child.WaitForExit();

            var result = ProcessQos.PinLikeCurrent(child);

            Assert.True(result.ExitedBeforePin);
        }

        /// <summary>The affinity of a process as a new <see cref="Process"/> object sees it (no cached value).</summary>
        private static IntPtr FreshAffinity(int processId)
        {
            using var fresh = Process.GetProcessById(processId);
            return fresh.ProcessorAffinity;
        }

        /// <summary>
        /// Something on the machine resets the affinity of busy processes after minutes; the guard puts a registered
        /// child back on its mask. The drift is made through a separate <see cref="Process"/> object, as another program
        /// (or the OS) does it: <see cref="Process.ProcessorAffinity"/> caches its value in the object, so a drift made through
        /// the registered object itself would update that object's cache and say nothing about what the guard sees.
        /// </summary>
        [Fact]
        public void AffinityGuard_RestoresDriftedChild()
        {
            if (!OperatingSystem.IsWindows())
            {
                return;
            }
            var hostMask = Process.GetCurrentProcess().ProcessorAffinity;
            var narrowMask = (IntPtr)(hostMask.ToInt64() & -hostMask.ToInt64());
            if (narrowMask == hostMask)
            {
                return; // single-CPU host: no drift to simulate
            }
            var psi = new ProcessStartInfo("ping", "-n 20 127.0.0.1")
            {
                UseShellExecute = false,
                CreateNoWindow = true,
                RedirectStandardOutput = true,
            };
            using var child = Process.Start(psi)!;
            try
            {
                child.ProcessorAffinity = narrowMask;
                Assert.Equal(narrowMask, child.ProcessorAffinity); // the object to be registered has the narrow mask cached

                // The drift and its assert come before Register: the guard watches nothing until then, so its 100 ms poll
                // cannot correct the drift between the drift and the assert (the assert below would be racy otherwise).
                // Without a Refresh in the guard the registered object's cached mask stays narrow, equals the
                // guard's mask and is never corrected, so the wait loop below ends at the deadline and the test is red.
                using (var other = Process.GetProcessById(child.Id))
                {
                    other.ProcessorAffinity = hostMask;
                }
                Assert.Equal(hostMask, FreshAffinity(child.Id)); // the drift is real

                using var guard = new AffinityGuard(narrowMask.ToInt64(), TimeSpan.FromMilliseconds(100), watchCurrentProcess: false);
                guard.Register(child, "ping");
                var deadline = DateTime.UtcNow.AddSeconds(3);
                while (FreshAffinity(child.Id) != narrowMask && DateTime.UtcNow < deadline)
                {
                    System.Threading.Thread.Sleep(50);
                }

                Assert.Equal(narrowMask, FreshAffinity(child.Id));
                Assert.True(guard.RepinsOf(child) >= 1);
            }
            finally
            {
                if (!child.HasExited)
                {
                    child.Kill();
                }
            }
        }

        /// <summary>
        /// The read path. <see cref="ProcessQos.AffinityOf"/> on a <see cref="Process"/> object that has already read
        /// the affinity must see a change made through another object of the same process (no cached value).
        /// </summary>
        [Fact]
        public void AffinityOf_SeesAffinityChangedThroughAnotherProcessObject()
        {
            if (!OperatingSystem.IsWindows())
            {
                return;
            }
            var hostMask = Process.GetCurrentProcess().ProcessorAffinity;
            var narrowMask = (IntPtr)(hostMask.ToInt64() & -hostMask.ToInt64());
            if (narrowMask == hostMask)
            {
                return; // single-CPU host: no second mask exists
            }
            var psi = new ProcessStartInfo("ping", "-n 20 127.0.0.1")
            {
                UseShellExecute = false,
                CreateNoWindow = true,
                RedirectStandardOutput = true,
            };
            using var child = Process.Start(psi)!;
            try
            {
                child.ProcessorAffinity = narrowMask;
                Assert.Equal(narrowMask.ToInt64(), ProcessQos.AffinityOf(child)); // reads (and, in the old code, caches) the narrow mask

                using (var other = Process.GetProcessById(child.Id))
                {
                    other.ProcessorAffinity = hostMask;
                }

                Assert.Equal(hostMask.ToInt64(), ProcessQos.AffinityOf(child));
                Assert.Equal(ProcessQos.FormatMask(hostMask.ToInt64()), ProcessQos.Describe(child)["affinityMask"]!.GetValue<string>());
            }
            finally
            {
                if (!child.HasExited)
                {
                    child.Kill();
                }
            }
        }

        [Fact]
        public void AffinityGuard_ExitedChild_DoesNotThrow()
        {
            if (!OperatingSystem.IsWindows())
            {
                return;
            }
            var psi = new ProcessStartInfo("cmd", "/c exit 0")
            {
                UseShellExecute = false,
                CreateNoWindow = true,
            };
            using var child = Process.Start(psi)!;
            child.WaitForExit();
            var guard = new AffinityGuard(Process.GetCurrentProcess().ProcessorAffinity.ToInt64(), TimeSpan.FromMilliseconds(50), watchCurrentProcess: false);
            guard.Register(child, "cmd");

            System.Threading.Thread.Sleep(150);
            guard.Dispose();

            Assert.Equal(0, guard.RepinsOf(child));
            Assert.Equal(0, guard.OptOutsOf(child));
        }

        [Fact]
        public void Describe_UsesUpperCaseHexMask()
        {
            if (!OperatingSystem.IsWindows())
            {
                return;
            }
            var json = ProcessQos.Describe(Process.GetCurrentProcess());

            var mask = json["affinityMask"]!.GetValue<string>();
            Assert.StartsWith("0x", mask, StringComparison.Ordinal);
            Assert.Equal("0x" + ((long)Process.GetCurrentProcess().ProcessorAffinity).ToString("X"), mask);
            if (PowerThrottling.CanQuery)
            {
                Assert.True(json["ecoQosOptedOut"]!.GetValue<bool>());
            }
        }
    }
}
