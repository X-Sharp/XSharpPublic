//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// <see cref="IdeParseOptions.VerifyReuse"/>: the outline model built from reused fragments differs from a full build of the same
    /// tree. The reuse fallback does not catch it, so the update reports it as <see cref="IdeFile.Crash"/>.
    /// </summary>
    internal sealed class ReuseVerificationException : Exception
    {
        public ReuseVerificationException(string message)
            : base(message)
        {
        }
    }
}
