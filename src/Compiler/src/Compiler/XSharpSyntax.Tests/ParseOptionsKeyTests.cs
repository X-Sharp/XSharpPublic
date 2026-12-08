//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using Xunit;

#nullable disable
namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The classifier starts a new new-parser document (a full parse with the current options) when the key of a parse
    /// is not the same as its document's (ParseOptionsKey, linked from the LanguageService). The options here stand in for
    /// XParseOptions: an immutable object that the project replaces when its options change.
    /// </summary>
    public class ParseOptionsKeyTests
    {
        private sealed class Options
        {
            internal Options(string dialect, params string[] values)
            {
                Dialect = dialect;
                Values = values;
            }
            internal string Dialect { get; }
            internal IList<string> Values { get; }
        }

        private sealed class Counted
        {
            internal int Describes;
            internal readonly ParseOptionsKeys<Options> Keys;
            internal Counted()
            {
                Keys = new ParseOptionsKeys<Options>(o =>
                {
                    Describes++;
                    return ParseOptionsKey.Describe(o.Dialect, o.Values);
                });
            }
        }

        [Fact]
        public void SameProjectAndOptionsObjectIsTheCachedKey()
        {
            var keys = new Counted();
            var project = new object();
            var options = new Options("VO", "define:DEBUG");
            var first = keys.Keys.KeyOf(project, options);
            // every version's parse asks again: no new describe, no new key
            for (int i = 0; i < 10; i++)
            {
                Assert.Same(first, keys.Keys.KeyOf(project, options));
            }
            Assert.Equal(1, keys.Describes);
            Assert.True(first.SameAs(keys.Keys.KeyOf(project, options)));
        }

        [Fact]
        public void AnotherProjectIsAnotherKeyEvenWithEqualOptions()
        {
            var keys = new Counted();
            var options = new Options("VO", "define:DEBUG");
            var first = keys.Keys.KeyOf(new object(), options);
            var second = keys.Keys.KeyOf(new object(), options);
            Assert.False(first.SameAs(second));
            Assert.False(second.SameAs(first));
        }

        [Fact]
        public void ReplacedOptionsWithEqualValuesAreTheSameKey()
        {
            var keys = new Counted();
            var project = new object();
            var first = keys.Keys.KeyOf(project, new Options("VO", "define:DEBUG", "vo1"));
            var second = keys.Keys.KeyOf(project, new Options("VO", "define:DEBUG", "vo1"));
            Assert.True(first.SameAs(second));
            Assert.Equal(2, keys.Describes);
        }

        [Fact]
        public void ChangedDefinesOrDialectAreAnotherKey()
        {
            var keys = new Counted();
            var project = new object();
            var first = keys.Keys.KeyOf(project, new Options("VO", "define:DEBUG"));
            Assert.False(first.SameAs(keys.Keys.KeyOf(project, new Options("VO", "define:RELEASE"))));
            Assert.False(first.SameAs(keys.Keys.KeyOf(project, new Options("Core", "define:DEBUG"))));
            Assert.False(first.SameAs(keys.Keys.KeyOf(project, new Options("VO"))));
        }

        [Fact]
        public void TheDescriptionKeepsValueBoundaries()
        {
            Assert.NotEqual(ParseOptionsKey.Describe("VO", new[] { "a b" }), ParseOptionsKey.Describe("VO", new[] { "a", "b" }));
            Assert.NotEqual(ParseOptionsKey.Describe("VO", new[] { "a" }), ParseOptionsKey.Describe("VOa", new string[0]));
            Assert.Equal(ParseOptionsKey.Describe("VO", null), ParseOptionsKey.Describe("VO", new string[0]));
        }

        [Fact]
        public void NoOptionsAndNoKeyCompareSafely()
        {
            var keys = new Counted();
            var project = new object();
            var none = keys.Keys.KeyOf(project, null);
            Assert.Null(none.Options);
            Assert.Equal(0, keys.Describes);
            Assert.True(none.SameAs(new ParseOptionsKey(project, null)));
            Assert.False(none.SameAs(null));
            Assert.False(none.SameAs(keys.Keys.KeyOf(project, new Options("VO"))));
            Assert.True(new ParseOptionsKey(null, null).SameAs(new ParseOptionsKey(null, null)));
        }
    }
}
