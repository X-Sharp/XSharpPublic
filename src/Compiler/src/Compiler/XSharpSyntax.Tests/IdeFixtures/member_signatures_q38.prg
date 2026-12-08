// dialect: Core
USING System
USING System.Collections
USING System.Collections.Generic

// Q38: the generic explicit-interface members of member_signatures.prg live here, so that the Q38 fixture-allowlist
// entries (which name no key) accept differences of this file only.
BEGIN NAMESPACE Fixture.SignaturesQ38

    CLASS Store<T> IMPLEMENTS IEnumerable<T>
        PRIVATE items AS List<T>

        METHOD IEnumerable<T>.GetEnumerator() AS IEnumerator<T>
            LOCAL e AS IEnumerator<T>
            e := items:GetEnumerator()
            RETURN e

    END CLASS

    CLASS VoStore

    METHOD IEnumerable<INT>.GetEnumerator() AS IEnumerator<INT> CLASS VoStore
        RETURN NULL

END NAMESPACE
