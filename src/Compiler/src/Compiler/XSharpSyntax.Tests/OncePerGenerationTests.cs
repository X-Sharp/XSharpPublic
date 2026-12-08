//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Threading;
using System.Threading.Tasks;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The classifier's option-off path parses a lex generation once (OncePerGeneration, linked from the
    /// LanguageService). The classifier holds JoinableTasks; these tests use plain Tasks, the mechanism is the same.
    /// </summary>
    public class OncePerGenerationTests
    {
        private static OncePerGeneration<Task<bool>> NewParses()
        {
            return new OncePerGeneration<Task<bool>>(parse => parse.IsFaulted || parse.IsCanceled);
        }

        [Fact]
        public async Task SecondCallerOfAGenerationAwaitsTheRunningParse()
        {
            var parses = NewParses();
            var release = new TaskCompletionSource<bool>(TaskCreationOptions.RunContinuationsAsynchronously);
            int count = 0;
            int results = 0;
            Func<Task<bool>> start = () => Task.Run(async () =>
            {
                Interlocked.Increment(ref count);
                await release.Task;
                Volatile.Write(ref results, 1);
                return true;
            });
            var first = parses.Take(1, start, out var firstStarted);
            var second = parses.Take(1, start, out var secondStarted);
            Assert.True(firstStarted);
            Assert.False(secondStarted);
            Assert.Same(first, second);
            Assert.False(second.IsCompleted);
            release.SetResult(true);
            Assert.True(await second);
            // the second caller returns only when the results of the parse are there
            Assert.Equal(1, Volatile.Read(ref results));
            Assert.True(await first);
            Assert.Equal(1, Volatile.Read(ref count));
        }

        [Fact]
        public void ConcurrentCallersOfAGenerationStartOneParse()
        {
            var parses = NewParses();
            const int threads = 4;
            for (long generation = 1; generation <= 200; generation++)
            {
                int count = 0;
                int started = 0;
                var parsesOfRound = new Task<bool>[threads];
                using (var barrier = new Barrier(threads))
                {
                    var callers = new Task[threads];
                    for (int i = 0; i < threads; i++)
                    {
                        int index = i;
                        long g = generation;
                        callers[i] = Task.Run(() =>
                        {
                            barrier.SignalAndWait();
                            parsesOfRound[index] = parses.Take(g, () =>
                            {
                                Interlocked.Increment(ref count);
                                return Task.Run(() => true);
                            }, out var mine);
                            if (mine)
                                Interlocked.Increment(ref started);
                        });
                    }
                    Task.WaitAll(callers);
                }
                Assert.Equal(1, count);
                Assert.Equal(1, started);
                foreach (var parse in parsesOfRound)
                {
                    Assert.Same(parsesOfRound[0], parse);
                    Assert.True(parse.Result);
                }
            }
        }

        [Fact]
        public void ACompletedGenerationIsNotParsedAgain()
        {
            var parses = NewParses();
            int count = 0;
            Func<Task<bool>> start = () =>
            {
                count++;
                return Task.FromResult(true);
            };
            parses.Take(7, start, out var started);
            Assert.True(started);
            var again = parses.Take(7, start, out started);
            Assert.False(started);
            Assert.True(again.IsCompleted);
            Assert.Equal(1, count);
        }

        [Fact]
        public void ANewerGenerationParsesAgain()
        {
            var parses = NewParses();
            int count = 0;
            Func<Task<bool>> start = () =>
            {
                count++;
                return Task.FromResult(true);
            };
            parses.Take(1, start, out _);
            parses.Take(2, start, out var started);
            Assert.True(started);
            parses.Take(2, start, out started);
            Assert.False(started);
            Assert.Equal(2, count);
        }

        [Fact]
        public void AnOlderGenerationParsesWithoutReplacingTheNewest()
        {
            var parses = NewParses();
            int count = 0;
            Func<Task<bool>> start = () =>
            {
                count++;
                return Task.FromResult(true);
            };
            parses.Take(2, start, out _);
            parses.Take(1, start, out var started);
            Assert.True(started);
            parses.Take(2, start, out started);
            Assert.False(started);
            Assert.Equal(2, count);
        }

        [Fact]
        public void AFailedParseIsParsedAgain()
        {
            var parses = NewParses();
            int count = 0;
            parses.Take(3, () =>
            {
                count++;
                return Task.FromException<bool>(new InvalidOperationException("parse failed"));
            }, out _);
            var again = parses.Take(3, () =>
            {
                count++;
                return Task.FromResult(true);
            }, out var started);
            Assert.True(started);
            Assert.True(again.Result);
            parses.Take(3, () => Task.FromResult(false), out started);
            Assert.False(started);
            Assert.Equal(2, count);

            var canceled = NewParses();
            canceled.Take(1, () => Task.FromCanceled<bool>(new CancellationToken(true)), out _);
            canceled.Take(1, () => Task.FromResult(true), out started);
            Assert.True(started);
        }

        [Fact]
        public async Task AWaiterOfAParseThatFailsParsesAgain()
        {
            // the classifier's second caller: awaits the running parse, sees it fail, takes the generation again
            var parses = NewParses();
            var fail = new TaskCompletionSource<bool>(TaskCreationOptions.RunContinuationsAsynchronously);
            _ = parses.Take(5, () => fail.Task, out _);
            var awaited = parses.Take(5, () => Task.FromResult(true), out var started);
            Assert.False(started);
            fail.SetException(new InvalidOperationException("parse failed"));
            await Assert.ThrowsAsync<InvalidOperationException>(() => awaited);
            var own = parses.Take(5, () => Task.FromResult(true), out started);
            Assert.True(started);
            Assert.True(await own);
        }

        [Fact]
        public void TheSameListRefilledInPlaceStillParses()
        {
            // The reverted attempt (d4b45767a1) keyed on the identity of XDocument's token list, which every lex refills
            // in place, so the old path froze after the first parse. The classifier bumps a generation per lex instead.
            var tokens = new List<int>();
            long generation = 0;
            var parses = NewParses();
            var parsed = new List<int>();
            for (int version = 1; version <= 5; version++)
            {
                tokens.Clear();
                tokens.Add(version);
                generation++;
                Func<Task<bool>> start = () =>
                {
                    parsed.Add(tokens[0]);
                    return Task.FromResult(true);
                };
                parses.Take(generation, start, out var started);
                Assert.True(started);
                parses.Take(generation, start, out started);
                Assert.False(started);
            }
            Assert.Equal(new[] { 1, 2, 3, 4, 5 }, parsed);
        }
    }
}
