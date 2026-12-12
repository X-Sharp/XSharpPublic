//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING Xunit

// The test classes share the runtime state (dialect, SET DEFAULT, open work
// areas), so they can't run in parallel.
[assembly: CollectionBehavior(DisableTestParallelization := TRUE)]
