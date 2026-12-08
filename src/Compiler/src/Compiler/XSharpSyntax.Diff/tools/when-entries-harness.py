r"""Standing confirmation harness for the allowlist entries with "when" (README section "Confirmation harness").

Usage (Python 3, from anywhere; -B so that no __pycache__ is written into the repository):
    python -I -B when-entries-harness.py [--allow-gone] <run-dir> <repo-root>

<run-dir> is the --out folder of a corpus run of XSharp.Syntax.Diff.exe (report.json, old-list.txt, old/NNNNN.json,
new/NNNNN.json). For every Allowlisted diff whose entry has "when" it counts X (matched) and Y (confirmed by the
entry's formula, computed from the diff's values, the old and new dumps and the source text, not with the runner's
predicates) per entry and entity kind, prints the diffs that are not confirmed, and exits with 1 when a diff is neither
confirmed nor in KNOWN_EXCEPTIONS, or an Allowlisted diff names a "when" entry the harness has no formula for (a new
"when" entry needs one here).

Every wave's corpus task runs it; X = Y is required for all "when" entries, except the diffs of KNOWN_EXCEPTIONS (file,
entry, key, field and the quirk that explains them): XsParser end quirks that an entry written for another quirk takes
first (first match wins), kept as known exceptions.
They are printed as "known" and do not fail the run; a known exception the run no longer produces is printed as "gone" and
fails the run (it is stale: delete it) unless --allow-gone is given, for a run of a partial corpus that cannot produce all of them.
Exit codes: 0 all confirmed, 1 a diff not confirmed / no formula / a gone known exception, 2 usage.

Formulas (independent mechanism checks):
- Q14(a) 33-39: the old element ends on its header line(s) (old endLine - startLine <= the line breaks in the old
  SourceCode) and the new element ends on a later line.
- Q14(a) locals 40: the owner has no old locals, or its old range is header-only.
- Q14(a) single-line 41, 42: the old element is on one line, the two characters after the old span.stop are CRLF and
  the new span.stop is the old one + 2.
- Q3/Q12 43-57, 79-81, 83-88, 90-95: the old span.stop is at or after the offset of the last non-blank character of
  the file (XsParser.prg:420-434 extends the last entity to the last token).
- Q4 58-60 (also ENDCLASS as the END token): the old span.stop is at or after the start of the parent type's last END block token and the old
  endLine at or after its line.
- Q13 (1) 61-63: the old span.stop is lower than the old span.start.
- unnamed local 64: the old local of the key has an empty name.
- Set( 65: the source at the block's token matches set[ \t]*\( (ignoring case); 66: the local is Value and an old
  block whose source starts with Set( lies in the owner's range.
- Q17 67, 68: Old - New >= 3 (the predicate is the formula itself).
- Q26 69-73: a global entity line (FUNCTION, PROCEDURE, DEFINE, GLOBAL, _DLL, ...) lies between the namespace's start
  line and the next END NAMESPACE line, or the line after the old end line is an END <member> line.
- Q5 74-76: the old SourceCode is one line (or the entity is a namespace), and the first source line after the old
  end line that is not blank, a /// line or an attribute line starts a type keyword.
- Q19 77, 78: the next old entity has XML doc; the last code character above its /// block is the old span.stop;
  New - Old is the distance from it to the last character of its line break.
- Q34 82: New is a proper suffix of Old, and Old's prefix is only blanks, line breaks, comments and # lines, with at
  least one comment or directive.
- Q3/Q12 97-99: the old span.stop is at or after the offset of the last non-blank character of the file, and the line of
  that character is not an #endregion, #endif or #include line.
- Q4 100-102: the old span.start lies before and the old span.stop at or after the first non-blank character of the line
  of the parent type's last END block token (the parent found as for 58-60; also ENDCLASS, the one
  end token of an XPP class).
- Q20 103-105: the old end line lies inside an #if/#else/#elif branch of the source text (or is the #endif line of its
  region, then the region's last branch counts), the new end line lies in front of that branch's directive line with only
  blank, comment and directive lines between, and no new entity starts inside the branch (the new parser saw no code there).
"""
import sys

# Only covers the modules imported after this line (the script itself is never cached by Python); the guarantee that no
# __pycache__ lands in the repository is that this script is run as a script, not imported, and -I keeps its folder off sys.path.
sys.dont_write_bytecode = True

import bisect  # noqa: E402
import collections  # noqa: E402
import json  # noqa: E402
import os  # noqa: E402
import re  # noqa: E402

TYPEKW = re.compile(r"^\s*(\[.*\]\s*;?\s*)?((PUBLIC|PRIVATE|INTERNAL|PROTECTED|STATIC|PARTIAL|SEALED|ABSTRACT|EXPORT|HIDDEN|UNSAFE|NEW|VIRTUAL)\s+)*"
                    r"(CLASS|STRUCTURE|STRUCT|INTERFACE|DELEGATE|ENUM|VOSTRUCT|UNION|RECORD|BEGIN\s+NAMESPACE)\b", re.I)
GLOBALENT = re.compile(r"^\s*((PUBLIC|PRIVATE|INTERNAL|STATIC|EXPORT|UNSAFE)\s+)*(FUNCTION|FUNC|PROCEDURE|PROC|DEFINE|GLOBAL|_DLL)\b", re.I)
ENDMEMBER = re.compile(r"^\s*END\s+(METHOD|FUNCTION|PROCEDURE|PROC|ACCESS|ASSIGN|CONSTRUCTOR|DESTRUCTOR|OPERATOR|PROPERTY|EVENT)\b", re.I)
ENDNS = re.compile(r"^\s*END\s+NAMESPACE\b", re.I)
SETCALL = re.compile(r"set[ \t]*\(", re.I)
ENDDIRECTIVE = re.compile(r"^\s*#(endregion|endif|include)\b", re.I)
IFOPEN = re.compile(r"^\s*#(if|ifdef|ifndef)\b", re.I)
IFBRANCH = re.compile(r"^\s*#(else|elif)\b", re.I)
IFCLOSE = re.compile(r"^\s*#endif\b", re.I)
TYPEKINDS = {"Class", "Structure", "Interface", "Delegate", "Enum", "VOStruct", "Union"}
# (file, entry index, key, field) -> the quirk that explains the unconfirmed match (one line each).
_R = "src/Runtime/"
_OPTIONGROUP = "Q11/Q14(a): end at the #include line before END CLASS, not covered by the Q14(a) formula"
_DONOTINCLUDE = "Q11 + #ifdef region: the last constructor runs over an #ifdef DONOTINCLUDE region and ends at its #endif before END CLASS, not at EOF (the Q3/Q12 entry takes it)"
_USUAL = "Q14(a): the operator keeps its header range before a #command line; the Q4 entry takes it first"
_TEXTBOX = "Q14(a) delta form on a multi-line property: the old end is its last token before the #include line (new = old + CRLF), the single-line formula needs one line"
_CQM = "Q19: the next VOSTRUCT has /// doc, the old end is the last code token (INT) before the trailing comment; the Q4 entry takes it first"
_R8 = "Q20/Q21: the last UNION member is followed by an #ifdef __VULCAN__ member; the old end runs into the region; the Q4 entry takes it first"
_ENDREGION = ("Q11: the last constructor ends at the #endregion line in front of END CLASS/END STRUCTURE (the token before the END line is the "
              "directive's), not at EOF; the Q3/Q12 entry takes it first")
_COLUMN = ("Q11/Q14(a): the method ends at the #include line in front of END CLASS, as OptionGroup's Button; the Q14(a) entry takes it first")
KNOWN_EXCEPTIONS = {
    (_R + "XSharp.VFP.UI/OptionGroup.prg", 34, "OptionGroup|Method|Button|0", "span.stop"): _OPTIONGROUP,
    (_R + "XSharp.VFP.UI/OptionGroup.prg", 36, "OptionGroup|Method|Button|0", "span.endLine"): _OPTIONGROUP,
    (_R + "XSharp.VFP.UI/OptionGroup.prg", 38, "OptionGroup|Method|Button|0", "span.endColumn"): _OPTIONGROUP,
    (_R + "VOSdkTyped/Source/VOSdk/GUI_Classes_SDK/Drawing/EllipseObject.prg", 44, "EllipseObject|Constructor|.ctor|2", "span.stop"): _DONOTINCLUDE,
    (_R + "VOSdkTyped/Source/VOSdk/GUI_Classes_SDK/Drawing/EllipseObject.prg", 49, "EllipseObject|Constructor|.ctor|2", "span.endLine"): _DONOTINCLUDE,
    (_R + "VOSdkTyped/Source/VOSdk/GUI_Classes_SDK/Drawing/EllipseObject.prg", 54, "EllipseObject|Constructor|.ctor|2", "span.endColumn"): _DONOTINCLUDE,
    (_R + "VOSdkTyped/Source/VOSdk/GUI_Classes_SDK/Drawing/PieObject.prg", 44, "PieObject|Constructor|.ctor|0", "span.stop"): _DONOTINCLUDE,
    (_R + "VOSdkTyped/Source/VOSdk/GUI_Classes_SDK/Drawing/PieObject.prg", 49, "PieObject|Constructor|.ctor|0", "span.endLine"): _DONOTINCLUDE,
    (_R + "VOSdkTyped/Source/VOSdk/GUI_Classes_SDK/Drawing/PieObject.prg", 54, "PieObject|Constructor|.ctor|0", "span.endColumn"): _DONOTINCLUDE,
    (_R + "VOSdkTyped/Source/VOSdk/GUI_Classes_SDK/Drawing/RectangleObject.prg", 44, "RectangleObject|Constructor|.ctor|1", "span.stop"): _DONOTINCLUDE,
    (_R + "VOSdkTyped/Source/VOSdk/GUI_Classes_SDK/Drawing/RectangleObject.prg", 49, "RectangleObject|Constructor|.ctor|1", "span.endLine"): _DONOTINCLUDE,
    (_R + "VOSdkTyped/Source/VOSdk/GUI_Classes_SDK/Drawing/RectangleObject.prg", 54, "RectangleObject|Constructor|.ctor|1", "span.endColumn"): _DONOTINCLUDE,
    (_R + "XSharp.RT/Types/Usual.prg", 58, "__Usual|Operator|IMPLICIT|22", "span.stop"): _USUAL,
    (_R + "XSharp.RT/Types/Usual.prg", 60, "__Usual|Operator|IMPLICIT|22", "span.endColumn"): _USUAL,
    (_R + "XSharp.VFP.UI/TextBox.prg", 42, "TextBox|Property|SelText|0", "span.endColumn"): _TEXTBOX,
    (_R + "VOSDK/Source/VOSDK/Report_Classes_SDK/Structures.prg", 58, "CQMQUERYFILE|Field|iQryFileType|0", "span.stop"): _CQM,
    (_R + "VOSDK/Source/VOSDK/Report_Classes_SDK/Structures.prg", 60, "CQMQUERYFILE|Field|iQryFileType|0", "span.endColumn"): _CQM,
    (_R + "VOSDK/Source/VOSDK/Win32_API_Library_SDK/WinNT.prg", 58, "_WINLARGE_INTEGER|Field|r8|0", "span.stop"): _R8,
    (_R + "VOSDK/Source/VOSDK/Win32_API_Library_SDK/WinNT.prg", 59, "_WINLARGE_INTEGER|Field|r8|0", "span.endLine"): _R8,
    (_R + "VOSDK/Source/VOSDK/Win32_API_Library_SDK/WinNT.prg", 60, "_WINLARGE_INTEGER|Field|r8|0", "span.endColumn"): _R8,
    (_R + "XSharp.RT/Types/ArrayBase.prg", 44, "__ArrayBase`1|Constructor|.ctor|6", "span.stop"): _ENDREGION,
    (_R + "XSharp.RT/Types/ArrayBase.prg", 49, "__ArrayBase`1|Constructor|.ctor|6", "span.endLine"): _ENDREGION,
    (_R + "XSharp.RT/Types/Binary.prg", 44, "__Binary|Constructor|.ctor|3", "span.stop"): _ENDREGION,
    (_R + "XSharp.RT/Types/Binary.prg", 49, "__Binary|Constructor|.ctor|3", "span.endLine"): _ENDREGION,
    (_R + "XSharp.RT/Types/Binary.prg", 54, "__Binary|Constructor|.ctor|3", "span.endColumn"): _ENDREGION,
    (_R + "XSharp.RT/Types/Currency.prg", 44, "__Currency|Constructor|.ctor|4", "span.stop"): _ENDREGION,
    (_R + "XSharp.RT/Types/Currency.prg", 49, "__Currency|Constructor|.ctor|4", "span.endLine"): _ENDREGION,
    (_R + "XSharp.RT/Types/Currency.prg", 54, "__Currency|Constructor|.ctor|4", "span.endColumn"): _ENDREGION,
    (_R + "XSharp.RT/Types/WinBool.prg", 44, "__WinBool|Constructor|.ctor|2", "span.stop"): _ENDREGION,
    (_R + "XSharp.RT/Types/WinBool.prg", 49, "__WinBool|Constructor|.ctor|2", "span.endLine"): _ENDREGION,
    (_R + "XSharp.RT/Types/WinBool.prg", 54, "__WinBool|Constructor|.ctor|2", "span.endColumn"): _ENDREGION,
    (_R + "XSharp.RT/Types/WinDate.prg", 44, "__WinDate|Constructor|.ctor|2", "span.stop"): _ENDREGION,
    (_R + "XSharp.RT/Types/WinDate.prg", 49, "__WinDate|Constructor|.ctor|2", "span.endLine"): _ENDREGION,
    (_R + "XSharp.RT/Types/WinDate.prg", 54, "__WinDate|Constructor|.ctor|2", "span.endColumn"): _ENDREGION,
    (_R + "XSharp.VFP.UI/Column.prg", 34, "Column|Method|OnEditingControlShowing|0", "span.stop"): _COLUMN,
    (_R + "XSharp.VFP.UI/Column.prg", 36, "Column|Method|OnEditingControlShowing|0", "span.endLine"): _COLUMN,
    (_R + "XSharp.VFP.UI/Column.prg", 38, "Column|Method|OnEditingControlShowing|0", "span.endColumn"): _COLUMN,
}


class Run:
    def __init__(self, run_dir, repo):
        self.run_dir, self.repo = run_dir, repo
        self.report = json.load(open(os.path.join(run_dir, "report.json"), encoding="utf-8"))
        files = [l.rstrip("\r\n") for l in open(os.path.join(run_dir, "old-list.txt"), encoding="utf-8") if l.strip()]
        self.index = {f.split("\t")[1]: i for i, f in enumerate(files)}
        self.cache = {}

    def side(self, side, path):
        k = (side, path)
        if k not in self.cache:
            self.cache[k] = json.load(open(os.path.join(self.run_dir, side, "%05d.json" % self.index[path]), encoding="utf-8"))
        return self.cache[k]

    def source(self, path):
        k = ("src", path)
        if k not in self.cache:
            self.cache[k] = open(os.path.join(self.repo, path), "rb").read().decode("utf-8-sig", errors="replace")
        return self.cache[k]


def keyed(entities):
    counts, out = {}, []
    for e in entities:
        p = "%s|%s|%s" % (e.get("parentPath") or "", e.get("kind") or "", e.get("name") or "")
        n = counts.get(p, 0)
        counts[p] = n + 1
        out.append((p + "|" + str(n), e))
    return out


def entity_key(d):
    return "|".join(d["key"].split("|")[:4])


def anchor(run, d, side="old"):
    ents = keyed(run.side(side, d["file"])["entities"])
    key = entity_key(d)
    for j, (k, e) in enumerate(ents):
        if k == key:
            return j, e, ents
    return None, None, ents


def line_starts(text):
    starts = [0]
    for i, c in enumerate(text):
        if c == "\n" or (c == "\r" and (i + 1 >= len(text) or text[i + 1] != "\n")):
            starts.append(i + 1)
    return starts


def line_text(text, starts, n):
    end = starts[n + 1] if n + 1 < len(starts) else len(text)
    return text[starts[n]:end].rstrip("\r\n")


def line_breaks(s):
    return (s or "").replace("\r\n", "\n").count("\n")


def header_only(e):
    return e["span"]["endLine"] - e["span"]["startLine"] <= line_breaks(e.get("sourceCode"))


def q14a(run, d):
    j, e, ents = anchor(run, d)
    _, n, _ = anchor(run, d, "new")
    return e is not None and n is not None and header_only(e) and n["span"]["endLine"] > e["span"]["endLine"]


def q14a_locals(run, d):
    j, e, ents = anchor(run, d)
    if e is None:
        return False
    locals_ = (run.side("old", d["file"]).get("localsByEntity") or {}).get(entity_key(d)) or []
    return len(locals_) == 0 or header_only(e)


def q14a_single(run, d):
    j, e, ents = anchor(run, d)
    _, n, _ = anchor(run, d, "new")
    if e is None or n is None or e["span"]["startLine"] != e["span"]["endLine"]:
        return False
    text = run.source(d["file"])
    stop = e["span"]["stop"]
    return text[stop + 1:stop + 3] == "\r\n" and n["span"]["stop"] == stop + 2


def q3(run, d):
    j, e, ents = anchor(run, d)
    return e is not None and e["span"]["stop"] >= len(run.source(d["file"]).rstrip()) - 1


def q4(run, d):
    j, e, ents = anchor(run, d)
    if e is None or not e.get("parentPath"):
        return False
    parent = None
    for k, p in ents[:j]:
        path = ((p.get("parentPath") or "") + "/" + (p.get("name") or "")) if p.get("parentPath") else (p.get("name") or "")
        if p.get("kind") in TYPEKINDS and path == e["parentPath"]:
            parent = p
    if parent is None:
        return False
    # an XPP class ends with the one block token ENDCLASS
    ends = [t for t in parent.get("blockTokens") or [] if t.get("type") in ("END", "ENDCLASS")]
    if not ends:
        return False
    last = ends[-1]
    return e["span"]["stop"] >= last["start"] and e["span"]["endLine"] >= last["line"]


def q13(run, d):
    j, e, ents = anchor(run, d)
    return e is not None and e["span"]["stop"] < e["span"]["start"]


def unnamed_local(run, d):
    parts = d["key"].split("|")
    return len(parts) >= 7 and parts[5] == ""


def set_call(run, d):
    start = int(d["key"].split("|")[1])
    return SETCALL.match(run.source(d["file"])[start:start + 40]) is not None


def set_value_local(run, d):
    parts = d["key"].split("|")
    if len(parts) < 7 or parts[5].lower() != "value":
        return False
    j, e, ents = anchor(run, d)
    if e is None:
        return False
    text = run.source(d["file"])
    for b in run.side("old", d["file"]).get("blocks") or []:
        s = (b.get("token") or {}).get("start")
        if s is not None and e["span"]["start"] <= s <= e["span"]["stop"] and SETCALL.match(text[s:s + 40]):
            return True
    return False


def q17(run, d):
    return int(d["old"]) - int(d["new"]) >= 3


def q26(run, d):
    j, e, ents = anchor(run, d)
    text = run.source(d["file"])
    starts = line_starts(text)
    nl = e["span"]["endLine"] + 1
    if nl < len(starts) and ENDMEMBER.match(line_text(text, starts, nl)):
        return True
    for n in range(e["span"]["startLine"] + 1, len(starts)):
        if ENDNS.match(line_text(text, starts, n)):
            return any(GLOBALENT.match(line_text(text, starts, m)) for m in range(e["span"]["startLine"] + 1, n))
    return False


def q5(run, d):
    j, e, ents = anchor(run, d)
    one = "\n" not in (e.get("sourceCode") or "").replace("\r\n", "\n").strip("\n") or e["kind"] == "Namespace"
    text = run.source(d["file"])
    starts = line_starts(text)
    n = e["span"]["endLine"] + 1
    while n < len(starts):
        t = line_text(text, starts, n).strip()
        if TYPEKW.match(t) or not (t == "" or t.startswith("///") or t.startswith("[")):
            break
        n += 1
    return one and n < len(starts) and bool(TYPEKW.match(line_text(text, starts, n)))


def code_end(line):
    """Index (in the line) of the last code character with // and closed /* */ comments removed; -1 if none."""
    out, i, last = line, 0, -1
    while i < len(out):
        if out.startswith("/*", i):
            close = out.find("*/", i + 2)
            i = len(out) if close < 0 else close + 2
            continue
        if out.startswith("//", i):
            break
        if out[i] not in " \t":
            last = i
        i += 1
    return last


def q19(run, d):
    j, e, ents = anchor(run, d)
    if j + 1 >= len(ents) or not ents[j + 1][1].get("xmlComments"):
        return False
    text = run.source(d["file"])
    starts = line_starts(text)
    doc = ents[j + 1][1]["span"]["startLine"]
    while doc - 1 >= 0 and line_text(text, starts, doc - 1).strip().startswith("///"):
        doc -= 1
    n = doc - 1
    while n >= 0 and code_end(line_text(text, starts, n)) < 0:
        n -= 1
    if n < 0:
        return False
    last_code = starts[n] + code_end(line_text(text, starts, n))
    if e["span"]["stop"] != last_code:
        return False
    nxt = starts[n + 1] if n + 1 < len(starts) else len(text)
    distance = (nxt - 1) - e["span"]["stop"]
    return int(d["new"]) - int(d["old"]) == distance


def q34(run, d):
    old, new = d["old"], d["new"]
    if not old or not new or len(old) <= len(new) or not old.endswith(new):
        return False
    prefix = old[: len(old) - len(new)]
    if not re.search(r"(//|/\*|^\s*#)", prefix, re.M):
        return False
    stripped = re.sub(r"/\*.*?\*/", "", prefix, flags=re.S)
    for line in stripped.splitlines():
        t = line.strip()
        if t and not t.startswith("//") and not t.startswith("#"):
            return False
    return True


def line_of(starts, offset):
    return bisect.bisect_right(starts, offset) - 1


def q3_eof(run, d):
    j, e, ents = anchor(run, d)
    if e is None:
        return False
    text = run.source(d["file"])
    last = len(text.rstrip()) - 1
    if last < 0 or e["span"]["stop"] < last:
        return False
    starts = line_starts(text)
    return not ENDDIRECTIVE.match(line_text(text, starts, line_of(starts, last)))


def q4_line(run, d):
    j, e, ents = anchor(run, d)
    if e is None or not e.get("parentPath"):
        return False
    parent = None
    for k, p in ents[:j]:
        path = ((p.get("parentPath") or "") + "/" + (p.get("name") or "")) if p.get("parentPath") else (p.get("name") or "")
        if p.get("kind") in TYPEKINDS and path == e["parentPath"]:
            parent = p
    # an XPP class ends with the one block token ENDCLASS
    ends = [t for t in (parent or {}).get("blockTokens") or [] if t.get("type") in ("END", "ENDCLASS")]
    if not ends:
        return False
    text = run.source(d["file"])
    starts = line_starts(text)
    first = starts[line_of(starts, ends[-1]["start"])]
    while first < ends[-1]["start"] and text[first] in " \t":
        first += 1
    # the member starts inside its type, in front of the END line (a member behind END CLASS with a CLASS clause is not Q4)
    return e["span"]["start"] < first <= e["span"]["stop"]


def if_branches(text, starts):
    """(open, close) 0-based lines of every #if/#else/#elif branch (its directive line and the next directive of its region);
    a branch whose region is closed by #endif carries that line as close, and is marked as the region's last branch."""
    out, stack = [], []
    for n in range(len(starts)):
        t = line_text(text, starts, n)
        if IFOPEN.match(t):
            stack.append(n)
        elif IFBRANCH.match(t) and stack:
            out.append((stack.pop(), n, False))
            stack.append(n)
        elif IFCLOSE.match(t) and stack:
            out.append((stack.pop(), n, True))
    return out


def q20(run, d):
    j, e, ents = anchor(run, d)
    _, n, _ = anchor(run, d, "new")
    if e is None or n is None:
        return False
    text = run.source(d["file"])
    starts = line_starts(text)
    end = e["span"]["endLine"]
    # the innermost branch that holds the old end line, or the last branch of the region whose #endif is the old end line
    held = [(o, c) for o, c, last in if_branches(text, starts) if o < end < c or (last and c == end)]
    if not held:
        return False
    o, c = max(held)
    if n["span"]["endLine"] >= o:
        return False
    for line in range(n["span"]["endLine"] + 1, o):
        t = line_text(text, starts, line).strip()
        if t and not (t.startswith("//") or t.startswith("/*") or t.startswith("#")):
            return False
    new_starts = [x["span"]["startLine"] for x in run.side("new", d["file"])["entities"] if x.get("span")]
    return not any(o < s < c for s in new_starts)


FORMULA = {}
for i in range(33, 40):
    FORMULA[i] = q14a
FORMULA[40] = q14a_locals
FORMULA[41] = FORMULA[42] = q14a_single
for i in list(range(43, 58)) + [79, 80, 81] + list(range(83, 89)) + list(range(90, 96)):
    FORMULA[i] = q3
for i in (58, 59, 60):
    FORMULA[i] = q4
for i in (61, 62, 63):
    FORMULA[i] = q13
FORMULA[64] = unnamed_local
FORMULA[65] = set_call
FORMULA[66] = set_value_local
FORMULA[67] = FORMULA[68] = q17
for i in range(69, 74):
    FORMULA[i] = q26
for i in (74, 75, 76):
    FORMULA[i] = q5
FORMULA[77] = FORMULA[78] = q19
FORMULA[82] = q34
for i in (97, 98, 99):
    FORMULA[i] = q3_eof
for i in (100, 101, 102):
    FORMULA[i] = q4_line
for i in (103, 104, 105):
    FORMULA[i] = q20


def when_entries(repo):
    path = os.path.join(repo, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Diff", "allowlist.json")
    entries = json.load(open(path, encoding="utf-8"))
    return {i for i, e in enumerate(entries) if e.get("when")}


def main():
    options = [a for a in sys.argv[1:] if a.startswith("--")]
    args = [a for a in sys.argv[1:] if not a.startswith("--")]
    if len(args) != 2 or any(o != "--allow-gone" for o in options):
        print("usage: when-entries-harness.py [--allow-gone] <run-dir> <repo-root>")
        sys.exit(2)
    allow_gone = "--allow-gone" in options
    run = Run(args[0], args[1])
    when = when_entries(args[1])
    missing = sorted(i for i in when if i not in FORMULA)
    x, y, bad, known = collections.Counter(), collections.Counter(), [], []
    seen = set()
    for d in run.report["diffs"]:
        a = d.get("allowlistIndex")
        if d["category"] != "Allowlisted" or a not in when:
            continue
        k = (a, d["key"].split("|")[1])
        x[k] += 1
        exception = (d["file"], a, d["key"], d["field"])
        if a in FORMULA and FORMULA[a](run, d):
            y[k] += 1
        elif exception in KNOWN_EXCEPTIONS:
            known.append(d)
            seen.add(exception)
        else:
            bad.append(d)
    for k in sorted(x):
        print("entry %d %-11s X %5d  Y %5d" % (k[0], k[1], x[k], y[k]))
    print("total X %d  Y %d  (known exceptions %d, not confirmed %d)" % (sum(x.values()), sum(y.values()), len(known), len(bad)))
    for d in known:
        e = (d["file"], d["allowlistIndex"], d["key"], d["field"])
        print("known:", d["allowlistIndex"], d["file"], d["key"], d["field"], d["old"], d["new"], "--", KNOWN_EXCEPTIONS[e])
    gone = sorted(set(KNOWN_EXCEPTIONS) - seen)
    for e in gone:
        print("gone (known exception not produced or now confirmed):", e[1], e[0], e[2], e[3])
    if gone and not allow_gone:
        print("FAIL: %d stale known exception(s): delete them from KNOWN_EXCEPTIONS (and the README table), or pass --allow-gone "
              "for a run of a partial corpus" % len(gone))
    for d in bad:
        print("NOT confirmed:", d["allowlistIndex"], d["file"], d["key"], d["field"], repr(d["old"])[:80], repr(d["new"])[:80])
    if missing:
        print("NO FORMULA for when entries:", missing)
    sys.exit(1 if bad or missing or (gone and not allow_gone) else 0)


if __name__ == "__main__":
    main()
