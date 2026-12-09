//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Threading.Tasks;
using Xunit;

#nullable disable
namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// A second ParseAsync of a version that the buffer's new-parser document handed over awaits that
    /// version's parse (HandedOverParse, linked from the LanguageService). The classifier holds JoinableTasks and calls it under
    /// _ideGate; these tests use plain Tasks, the mechanism is the same.
    /// </summary>
    public class HandedOverParseTests
    {
        private static HandedOverParse<Task<bool>> NewParses()
        {
            return new HandedOverParse<Task<bool>>(parse => parse.IsFaulted || parse.IsCanceled);
        }

        [Fact]
        public async Task SecondCallerOfAVersionJoinsTheRunningParse()
        {
            var parses = NewParses();
            var state = new object();
            var version = new object();
            var release = new TaskCompletionSource<bool>(TaskCreationOptions.RunContinuationsAsynchronously);
            var running = release.Task;
            _ = parses.Set(state, version, running);
            Assert.True(parses.TryJoin(state, version, out var joined));
            Assert.Same(running, joined);
            Assert.False(joined.IsCompleted);
            release.SetResult(true);
            Assert.True(await joined);
        }

        [Fact]
        public void ACompletedParseIsJoined()
        {
            var parses = NewParses();
            var state = new object();
            var version = new object();
            var done = Task.FromResult(true);
            parses.Set(state, version, done);
            Assert.True(parses.TryJoin(state, version, out var joined));
            Assert.Same(done, joined);
            // a parse that completed with false (its version was superseded) is done as well: its callers are stale too
            var stale = Task.FromResult(false);
            parses.Set(state, version, stale);
            Assert.True(parses.TryJoin(state, version, out joined));
            Assert.Same(stale, joined);
        }

        [Fact]
        public void AFailedParseIsNotTakenAsDone()
        {
            var parses = NewParses();
            var state = new object();
            var version = new object();
            parses.Set(state, version, Task.FromException<bool>(new InvalidOperationException()));
            Assert.False(parses.TryJoin(state, version, out var joined));
            Assert.Null(joined);
            var canceled = new TaskCompletionSource<bool>();
            canceled.SetCanceled();
            parses.Set(state, version, canceled.Task);
            Assert.False(parses.TryJoin(state, version, out _));
            // the caller parses again and records its parse: that one is joined
            var again = Task.FromResult(true);
            parses.Set(state, version, again);
            Assert.True(parses.TryJoin(state, version, out joined));
            Assert.Same(again, joined);
        }

        [Fact]
        public void AnotherVersionOrStateIsNotJoined()
        {
            var parses = NewParses();
            var state = new object();
            var version = new object();
            parses.Set(state, version, Task.FromResult(true));
            // a new version (typing) parses
            Assert.False(parses.TryJoin(state, new object(), out _));
            // a new state of the same version (project or options changed) parses
            Assert.False(parses.TryJoin(new object(), version, out _));
            // the newest hand-over replaces the older one
            var newState = new object();
            var newer = Task.FromResult(true);
            parses.Set(newState, version, newer);
            Assert.False(parses.TryJoin(state, version, out _));
            Assert.True(parses.TryJoin(newState, version, out var joined));
            Assert.Same(newer, joined);
        }

        [Fact]
        public void ANewStateHandsBackTheReplacedStatesParse()
        {
            var parses = NewParses();
            var state = new object();
            var version = new object();
            var first = Task.FromResult(true);
            Assert.Null(parses.Set(state, version, first));
            Assert.True(parses.IsCurrentState(state));
            // a new version of the same state: nothing to wait for, the state stays current
            Assert.Null(parses.Set(state, new object(), Task.FromResult(true)));
            Assert.True(parses.IsCurrentState(state));
            // a new state of the same version gets the replaced state's last parse (to run after it); the old one is
            // no longer current (its parse does not install)
            var running = new TaskCompletionSource<bool>().Task;
            parses.Set(state, version, running);
            var newState = new object();
            Assert.Same(running, parses.Set(newState, version, Task.FromResult(true)));
            Assert.False(parses.IsCurrentState(state));
            Assert.True(parses.IsCurrentState(newState));
        }

        /// <summary>
        /// The same version handed over again under the same state (the UDC rebuild's full reparse after
        /// ForceFullParse, while the pending parse of that version may still convert and apply) gets the earlier parse to run
        /// after, so the lenient model never applies last.
        /// </summary>
        [Fact]
        public void TheSameVersionAgainHandsBackItsEarlierParse()
        {
            var parses = NewParses();
            var state = new object();
            var version = new object();
            var pending = new TaskCompletionSource<bool>().Task;
            Assert.Null(parses.Set(state, version, pending));
            var rebuild = Task.FromResult(true);
            Assert.Same(pending, parses.Set(state, version, rebuild));
            Assert.True(parses.IsCurrentState(state));
            Assert.True(parses.TryJoin(state, version, out var joined));
            Assert.Same(rebuild, joined);
            // the next version waits for nothing
            Assert.Null(parses.Set(state, new object(), Task.FromResult(true)));
        }

        [Fact]
        public void NothingHandedOverIsNotJoined()
        {
            var parses = NewParses();
            Assert.False(parses.TryJoin(new object(), new object(), out var joined));
            Assert.Null(joined);
            Assert.False(parses.TryJoin(null, null, out _));
        }
    }
}
