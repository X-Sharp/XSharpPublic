//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Text.RegularExpressions;
using XSharp.Syntax.Ide;

namespace XSharp.Syntax.Diff
{
    /// <summary>
    /// Gives every Mismatch diff of a file exactly one cause. The rules are applied in order, the first
    /// match wins; diffs of the other categories keep <see cref="IdeDiff.Cause"/> null. The cause does not influence the
    /// classification or the exit code.
    /// <list type="number">
    /// <item>The dialect class quirks, each only in files of its dialect: XBase++ (<see cref="XppQuirk"/>) and
    /// FoxPro (<see cref="FoxQuirk"/>: Q102-Q110, Q112-Q114 and the FoxPro form of Q73).</item>
    /// <item>Q41 and Q38: an Entities Missing/Extra pair of a partial class part spelled differently, or of a
    /// generic explicit interface member, and the Locals Missing/Extra of their owners (<see cref="FileContext.PairQuirkOf"/>).
    /// Before the cascade rule, which would otherwise take the pair (the Missing entity has a new partner at its start).</item>
    /// <item>Q67 behind a stray END (<see cref="FileContext.IsBehindStrayEnd"/>): the Missing/Extra pair of a
    /// method that XsParser's stray END line made global, and the locals of both owners; before the cascade rule for the same reason.</item>
    /// <item><see cref="Cascade"/>: a Locals Missing/Extra whose owner entity key is the key of an Entities Missing/Extra
    /// diff of the file; an Entities Missing whose old span start is the span start of a new entity with another key, and
    /// its Extra partner (an Entities Extra whose new span start is such a start); <see cref="Fact.ParentKeyDiffers"/> unless
    /// the anchor is an EnumMember (ENUM members reach rule 3 although their skipped Enum is
    /// Missing). <see cref="Fact.ParentKeyDiffers"/> is false without an old element, so the rule also covers anchorless diffs from the
    /// new side: an Entities Extra is cascade when the parent type entity its key's ParentPath
    /// resolves to in the new file (the nearest preceding type entity with that path) is the key of an Entities
    /// Missing/Extra diff, or when its ParentPath names no type entity of the old file. A Locals Extra whose owner entity is
    /// Extra is already covered by the first case (its owner key is the key of an Entities Extra diff).
    /// The Entities Missing/Extra keys are taken from the diffs of every category (an unsupported parent counts).</item>
    /// <item>Q34: a customAttributes diff whose Old is leading trivia plus New (<see cref="IsLeadingTriviaCustomAttributes"/>).</item>
    /// <item>The quirks that the #if region around a diff's line does not explain: Q20 (a span end with
    /// <see cref="Fact.OldStopInExcludedCode"/>; the (Global Scope) entity of a file whose code is all excluded,
    /// <see cref="GlobalScopeQuirk"/>, which gives Q75 for a file without code), Q3/Q12 (a span end of the last entity with
    /// <see cref="Fact.OldStopAtEof"/>) and Q21 (<see cref="IsDocCommentAcrossExcludedCode"/>).</item>
    /// <item>The two <c>attributes</c> rules (an old SourceCode starting with "[", its anchorless Extra twin, and an
    /// old entity with customAttributes) are retired: attribute lists are nodes, so these diffs
    /// reach the quirk rules below.</item>
    /// <item>XsParser quirks, only on the fields named: Q26 (<see cref="Fact.OldNamespacePopped"/>), Q3/Q12 (<see cref="Fact.OldIsLastEntity"/>, Entities span end
    /// fields span.stop, span.endLine, span.endColumn), Q14a (<see cref="Fact.OldNextIsPseudo"/> or a next old entity USING;
    /// Entities span end fields or Locals ExtraInNew), Q4 (<see cref="Fact.OldNextHasOtherParent"/>, Entities span end fields), Q13
    /// (<see cref="Fact.OldStopBeforeStart"/>, Entities span.*), unnamed-local (<see cref="Fact.OldLocalUnnamed"/>), Set(
    /// (<see cref="Fact.OldSetCallBlock"/> or <see cref="Fact.OldSetCallValueLocal"/>), Q17
    /// (<see cref="Fact.LineShiftIsPrefixNewlines"/>), Q19 (<see cref="Fact.OldHasXmlDoc"/>, Entities span.stop or
    /// span.endColumn with Old − New = −2; or <see cref="Fact.LineEndBeforeNextXmlDoc"/>; or
    /// <see cref="Fact.OnlyTriviaBeforeNextXmlDoc"/> with the new end inside that trivia gap), Q5
    /// (<see cref="Fact.OldEndsBeforeNextType"/>, span end fields; or <see cref="Fact.OldLastTypeToEof"/>),
    /// the type-text quirks Q22, Q23, Q24, Q27 and
    /// Q28 by the shape of the old and new value (<see cref="TypeTextQuirk"/>; the parameter's or local's other
    /// fields follow, <see cref="AdoptTypeTextSiblingCauses"/>), and Q39/Q32 (a nameless old parameter,
    /// <see cref="NamelessParameterQuirk"/>), Q40 (<see cref="IsConstraintTrailingBlank"/>) and Q16
    /// (<see cref="IsExpressionCutAtComparison"/>), and Q42 (<see cref="IsAccessorLoneEnd"/>), Q43
    /// (<see cref="IsGlobalConstFirstDeclarator"/>), Q44 (<see cref="IsVoDllEntryPoint"/>), Q46
    /// (<see cref="IsVoStructNamespaceLost"/>), Q48 (<see cref="IsMemberLineField"/>), Q49
    /// (<see cref="IsParameterTypeIsClause"/>), Q50 (<see cref="IsInitializerCutAtIs"/>) and Q51
    /// (<see cref="IsEndColumnOfMultiLineToken"/>), and the statement quirks Q14c, Q47, Q52-Q55, Q57, Q59, Q62,
    /// Q64-Q67, Q73 and Q68 (<see cref="StatementQuirk"/>), Q69 (<see cref="IsTupleTypeQuirk"/>), Q4 behind a local
    /// function (<see cref="FileContext.OldEndOverParentEndBehindLocalFunction"/>) and Q4 with <see cref="Fact.OldStopPastParentEnd"/>.
    /// Q14a is tightened (the USING form needs a header range, <see cref="FileContext.OldRangeIsHeader"/>), Q5 (the EOF form needs
    /// the new end at or after the last old child, <see cref="FileContext.NewEndNotBeforeLastChild"/>), Q16, Q50, Q53 and Q62 (see
    /// their methods). The span rules are limited to the Entities area: the
    /// entity predicates of a Locals diff describe its owner, whose range does not move the local's span.</item>
    /// <item>Behind all of them (<see cref="ResidueQuirk"/>): the Q4 namespace form, the Q26 file-wide form, Q46 for any
    /// type kind, the Q16 split form, Q73 for a block across a COPY STRUCTURE entity, Q15 for an END line with more tokens, Q31,
    /// and the new quirks Q79 (blocks in a directive's result text), Q80 (a member line XsParser reads as a statement), Q81 (texts built
    /// from token texts) and Q82 (the end column behind ';' delimiters).</item>
    /// <item>Q42 for an ENUM closed by a lone END in front of the cascade rule
    /// (<see cref="IsBehindLoneEndEnum"/>); Q83 and the Q14c loop form among the Blocks statement quirks, Q84, Q89, Q90, Q91 and the
    /// widened Q53, Q59, Q64, Q71 among the Locals ones; Q85/Q86, Q90, Q91, Q81 (leading U+FEFF) and Q82 (enum member columns)
    /// in the residue; the widened Q16, Q22, Q23, Q50 and Q69 in their own rules; then S2 (<see cref="OccurrenceShiftQuirk"/>).</item>
    /// <item><see cref="IfRegion"/>: <see cref="Fact.InsideIfRegion"/>; behind every quirk rule (S1).</item>
    /// <item><see cref="Enum"/>: <see cref="Fact.EnumMember"/>; after the quirk rules, since the new parser parses enums.</item>
    /// <item><see cref="Cascade"/>: a span end diff of an entity whose next old entity is an Entities MissingInNew diff (the
    /// new side's end runs over the entity it does not see), or a blockTokens diff without an old value (the END
    /// tokens the new side finds behind that entity).</item>
    /// <item><see cref="IfContains"/>: <see cref="Fact.ContainsIfRegion"/>.</item>
    /// <item>The <c>member-kind</c> rule (members of VOStruct/Union types) is retired: the
    /// VOSTRUCT/UNION members are parsed and the corpus has no member-kind Mismatch left.</item>
    /// <item><see cref="Unattributed"/>: the rest.</item>
    /// </list>
    /// <see cref="AttributionError"/> is set by the runner (DiffRun) on the Mismatches of a file whose attribution threw.
    /// </summary>
    public static class CauseAttributor
    {
        public const string Cascade = "cascade";
        public const string IfRegion = "if-region";
        public const string Enum = "enum";
        public const string Q3Q12 = "xsparser:Q3/Q12";
        public const string Q14a = "xsparser:Q14a";
        public const string Q4 = "xsparser:Q4";
        public const string Q13 = "xsparser:Q13";
        public const string UnnamedLocal = "xsparser:unnamed-local";
        public const string SetCall = "xsparser:Set(";
        public const string Q17 = "xsparser:Q17";
        public const string Q19 = "xsparser:Q19";
        public const string Q5 = "xsparser:Q5";
        public const string Q22 = "xsparser:Q22";
        public const string Q23 = "xsparser:Q23";
        public const string Q24 = "xsparser:Q24";
        public const string Q26 = "xsparser:Q26";
        public const string Q27 = "xsparser:Q27";
        public const string Q28 = "xsparser:Q28";
        public const string Q16 = "xsparser:Q16";
        public const string Q32 = "xsparser:Q32";
        public const string Q34 = "xsparser:Q34";
        public const string Q38 = "xsparser:Q38";
        public const string Q39 = "xsparser:Q39";
        public const string Q40 = "xsparser:Q40";
        public const string Q41 = "xsparser:Q41";
        public const string Q42 = "xsparser:Q42";
        public const string Q43 = "xsparser:Q43";
        public const string Q44 = "xsparser:Q44";
        public const string Q46 = "xsparser:Q46";
        public const string Q48 = "xsparser:Q48";
        public const string Q49 = "xsparser:Q49";
        public const string Q50 = "xsparser:Q50";
        public const string Q51 = "xsparser:Q51";
        public const string Q14c = "xsparser:Q14c";
        public const string Q47 = "xsparser:Q47";
        public const string Q52 = "xsparser:Q52";
        public const string Q53 = "xsparser:Q53";
        public const string Q54 = "xsparser:Q54";
        public const string Q55 = "xsparser:Q55";
        public const string Q57 = "xsparser:Q57";
        public const string Q59 = "xsparser:Q59";
        public const string Q62 = "xsparser:Q62";
        public const string Q64 = "xsparser:Q64";
        public const string Q65 = "xsparser:Q65";
        public const string Q66 = "xsparser:Q66";
        public const string Q67 = "xsparser:Q67";
        public const string Q73 = "xsparser:Q73";
        public const string Q74 = "xsparser:Q74";
        public const string Q20 = "xsparser:Q20";
        public const string Q21 = "xsparser:Q21";
        public const string Q68 = "xsparser:Q68";
        public const string Q71 = "xsparser:Q71";
        public const string Q69 = "xsparser:Q69";
        public const string Q75 = "xsparser:Q75";
        public const string Q15 = "xsparser:Q15";
        public const string Q31 = "xsparser:Q31";
        public const string Q83 = "xsparser:Q83";
        public const string Q84 = "xsparser:Q84";
        public const string Q85 = "xsparser:Q85";
        public const string Q86 = "xsparser:Q86";
        public const string Q89 = "xsparser:Q89";
        public const string Q90 = "xsparser:Q90";
        public const string Q91 = "xsparser:Q91";
        public const string Q79 = "xsparser:Q79";
        public const string Q80 = "xsparser:Q80";
        public const string Q81 = "xsparser:Q81";
        public const string Q82 = "xsparser:Q82";
        public const string Q94 = "xsparser:Q94";
        public const string Q95 = "xsparser:Q95";
        public const string Q96 = "xsparser:Q96";
        public const string Q97 = "xsparser:Q97";
        public const string Q98 = "xsparser:Q98";
        public const string Q99 = "xsparser:Q99";
        public const string Q100 = "xsparser:Q100";
        public const string Q101 = "xsparser:Q101";
        public const string Q102 = "xsparser:Q102";
        public const string Q103 = "xsparser:Q103";
        public const string Q104 = "xsparser:Q104";
        public const string Q105 = "xsparser:Q105";
        public const string Q106 = "xsparser:Q106";
        public const string Q107 = "xsparser:Q107";
        public const string Q108 = "xsparser:Q108";
        public const string Q109 = "xsparser:Q109";
        public const string Q110 = "xsparser:Q110";
        public const string Q111 = "xsparser:Q111";
        public const string Q112 = "xsparser:Q112";
        public const string Q113 = "xsparser:Q113";
        public const string Q114 = "xsparser:Q114";
        public const string Q115 = "xsparser:Q115";
        /// <summary>XsParser builds no entity for the FoxPro main program (<see cref="IsFoxMainProgramDiff"/>).</summary>
        public const string Q116 = "xsparser:Q116";
        public const string IfContains = "if-contains";
        public const string Unattributed = "unattributed";
        public const string AttributionError = "attribution-error";

        private static readonly HashSet<string> SpanEndFields = new HashSet<string>(StringComparer.Ordinal)
        {
            "span.stop", "span.endLine", "span.endColumn",
        };

        /// <summary>Sets <see cref="IdeDiff.Cause"/> on every Mismatch of one file (<paramref name="fileDiffs"/> are all diffs of that file).</summary>
        /// <param name="commandLines">The opaque UDC lines of the new side (<see cref="IdeCommandLine"/>); null: none known (Q115 does not apply).</param>
        public static void Attribute(IReadOnlyList<IdeDiff> fileDiffs, IdeFile oldFile, IdeFile newFile, OldFacts facts,
            IReadOnlyList<IdeCommandLine> commandLines = null)
        {
            if (fileDiffs == null) throw new ArgumentNullException(nameof(fileDiffs));
            if (oldFile == null) throw new ArgumentNullException(nameof(oldFile));
            if (newFile == null) throw new ArgumentNullException(nameof(newFile));
            if (facts == null) throw new ArgumentNullException(nameof(facts));
            if (!fileDiffs.Any(d => d.Category == DiffCategory.Mismatch))
            {
                return;
            }
            facts.UseFileDiffs(fileDiffs);
            var file = new FileContext(fileDiffs, new EntityIndex(oldFile), new EntityIndex(newFile), oldFile, newFile, facts, commandLines);
            foreach (var d in fileDiffs)
            {
                if (d.Category == DiffCategory.Mismatch)
                {
                    d.Cause = CauseOf(d, file, facts);
                }
            }
            AdoptTypeTextSiblingCauses(fileDiffs);
        }

        /// <param name="occurrenceShift">false while <see cref="OccurrenceShiftQuirk"/> asks for the cause of a one-sided local, so
        /// that the rule does not call itself.</param>
        private static string CauseOf(IdeDiff d, FileContext file, OldFacts facts, bool occurrenceShift = true)
        {
            // the XBase++ class quirks, only in XPP files and in front of the cascade rule (which would
            // otherwise take the members XsParser never builds and the ends that run over them)
            var xppQuirk = XppQuirk(d, file, facts);
            if (xppQuirk != null) return xppQuirk;
            // the FoxPro class quirks, only in FoxPro files and in front of the cascade rule (which would otherwise
            // take the nameless methods and the members XsParser does not build)
            var foxQuirk = FoxQuirk(d, file, facts);
            if (foxQuirk != null) return foxQuirk;
            var pairQuirk = file.PairQuirkOf(d);
            if (pairQuirk != null) return pairQuirk;
            // the methods behind a Q67 stray END are global for XsParser, members for the new side
            if (file.IsBehindStrayEnd(d, facts)) return Q67;
            // the ENUM closed by a lone END; before the cascade rule, which would otherwise take the pair behind it
            if (IsBehindLoneEndEnum(d, file, facts)) return Q42;
            if (IsCascade(d, file, facts)) return Cascade;
            if (IsLeadingTriviaCustomAttributes(d)) return Q34;

            bool entities = d.Area == IdeArea.Entities;
            bool spanEnd = entities && d.Field != null && SpanEndFields.Contains(d.Field);
            // XsParser mechanisms that the #if region around the diff's line does not explain
            if (spanEnd && (facts.Has(Fact.OldStopInExcludedCode, d) || facts.TypeHeaderEndsInExcludedCode(d))) return Q20;
            var globalScope = GlobalScopeQuirk(d, file, facts);
            if (globalScope != null) return globalScope;
            if (spanEnd && facts.Has(Fact.OldIsLastEntity, d) && facts.Has(Fact.OldStopAtEof, d)) return Q3Q12;
            if (IsDocCommentAcrossExcludedCode(d, file, facts)) return Q21;

            if (facts.Has(Fact.OldNamespacePopped, d)) return Q26;
            if (spanEnd && facts.Has(Fact.OldIsLastEntity, d)) return Q3Q12;
            if (spanEnd && facts.Has(Fact.OldNextIsPseudo, d)) return Q14a;
            if (d.Area == IdeArea.Locals && d.Rule == DiffRule.ExtraInNew && facts.Has(Fact.OldNextIsPseudo, d)) return Q14a;
            // the USING form only for an old range that is the header (USING is added without WithEnd)
            if ((spanEnd || (d.Area == IdeArea.Locals && d.Rule == DiffRule.ExtraInNew))
                && file.OldNextIsUsing(IdeLookup.EntityKeyOf(d)) && file.OldRangeIsHeader(IdeLookup.EntityKeyOf(d), d.Area == IdeArea.Locals)) return Q14a;
            if (spanEnd && facts.Has(Fact.OldNextHasOtherParent, d)) return Q4;
            if (spanEnd && file.OldEndOverParentEndBehindLocalFunction(d.Key)) return Q4;
            if (spanEnd && facts.Has(Fact.OldStopPastParentEnd, d)) return Q4;
            if (entities && d.Field != null && d.Field.StartsWith("span.", StringComparison.Ordinal) && facts.Has(Fact.OldStopBeforeStart, d)) return Q13;
            if (facts.Has(Fact.OldLocalUnnamed, d)) return UnnamedLocal;
            if (facts.Has(Fact.OldSetCallBlock, d) || facts.Has(Fact.OldSetCallValueLocal, d)) return SetCall;
            if (facts.Has(Fact.LineShiftIsPrefixNewlines, d)) return Q17;
            if (entities && (d.Field == "span.stop" || d.Field == "span.endColumn") && Delta(d) == -2 && facts.Has(Fact.OldHasXmlDoc, d)) return Q19;
            if (facts.Has(Fact.LineEndBeforeNextXmlDoc, d)) return Q19;
            if (spanEnd && facts.Has(Fact.OnlyTriviaBeforeNextXmlDoc, d) && file.NewEndInTriviaGap(d.Key)) return Q19;
            if (spanEnd && (facts.Has(Fact.OldEndsBeforeNextType, d) || (facts.Has(Fact.OldLastTypeToEof, d) && file.NewEndNotBeforeLastChild(d.Key)))) return Q5;
            var typeText = TypeTextQuirk(d, file);
            if (typeText != null) return typeText;
            if (IsTupleTypeQuirk(d, file) || IsTupleInGenericBlanks(d)) return Q69;
            // the other forms of Q22, and the field form of Q16
            if (IsNestedGenericLoss(d, file, facts)) return Q22;
            if (IsAsClauseInValue(d, file)) return Q16;
            var parameter = NamelessParameterQuirk(d, file);
            if (parameter != null) return parameter;
            if (IsConstraintTrailingBlank(d)) return Q40;
            if (IsExpressionCutAtComparison(d)) return Q16;
            // the quirks of the VO entities and of the member-body rules
            if (IsAccessorLoneEnd(d, file) || IsMemberLoneEndToken(d, file, facts)) return Q42;
            if (IsGlobalConstFirstDeclarator(d, file, facts)) return Q43;
            if (IsVoDllEntryPoint(d)) return Q44;
            if (IsVoStructNamespaceLost(d, file)) return Q46;
            if (IsMemberLineField(d, file, facts)) return Q48;
            if (IsParameterTypeIsClause(d, file)) return Q49;
            if (IsInitializerCutAtIs(d, file, facts)) return Q50;
            if (IsEndColumnOfMultiLineToken(d, file, facts)) return Q51;
            // the quirks of the statements (Q52-Q64) and Q65-Q67 found in the corpus migration
            var statementQuirk = StatementQuirk(d, file, facts);
            if (statementQuirk != null) return statementQuirk;
            // the residue, behind every earlier quirk rule so that none of their lines moves
            var residueQuirk = ResidueQuirk(d, file, facts, spanEnd);
            if (residueQuirk != null) return residueQuirk;
            // S2: the locals behind a quirk-dropped or quirk-added local pair with the wrong partner
            if (occurrenceShift && d.Area == IdeArea.Locals)
            {
                var shifted = OccurrenceShiftQuirk(d, file, facts);
                if (shifted != null) return shifted;
            }
            // the locals-pass and token quirks seen on the XPP files (dialect independent mechanisms, behind every
            // earlier quirk rule so that no Core/VO line moves)
            var preprocessorQuirk = LocalsPassQuirk(d, file, facts);
            if (preprocessorQuirk != null) return preprocessorQuirk;
            // a statement the rule set claims is a UDC statement for the new parser whatever the old parser read there
            if (IsClaimedUdcStatementDiff(d, file)) return Q115;
            // S1: behind the quirk rules, so that a quirk inside an #if region (active or not) is that quirk; whole
            // files wrapped in #ifndef X hid the known quirks of their lines
            if (facts.Has(Fact.InsideIfRegion, d)) return IfRegion;

            // after the quirk rules: enums are parsed, so a member diff is only an `enum` cause
            // when no quirk explains it
            if (facts.Has(Fact.EnumMember, d)) return Enum;
            if ((spanEnd || (entities && d.Field != null && d.Field.StartsWith("blockTokens[", StringComparison.Ordinal) && d.Old == null))
                && file.NextOldEntityIsMissing(d.Key)) return Cascade;
            if (facts.Has(Fact.ContainsIfRegion, d)) return IfContains;
            return Unattributed;
        }

        // ---- the XBase++ class quirks (XPP files only) ----

        /// <summary>
        /// The XBase++ class quirks, in an XPP file only (null otherwise):
        /// <list type="bullet">
        /// <item>Q94: XsParser.ParseEntity sends every METHOD line of the XPP dialect to ParseXppMethod (XsParser.prg:1497-1502), which
        /// outside an XPP class reads it with ParseXppMethodImplementation: the member gets Modifiers.None (:4084) and is attached by
        /// FindXPPClass("") (:4089-4091), so a method of a Core-style class (<c>CLASS Foo</c> ... <c>END CLASS</c>, an ordinary class
        /// for HasXppEndClass) loses its visibility and, behind an earlier XPP class, would become a member of that class. The adapter
        /// keeps the Core method (<see cref="IsCoreClassMethodInXppFile"/>).</item>
        /// <item>Q95: XsParser.IsStartOfEntity takes ACCESS, ASSIGN and CLASS only before an identifier (XsParser.prg:855-863,
        /// 897-904; METHOD is no soft keyword), and ParseXppMethodInLine expects METHOD behind INLINE [CLASS|STATIC] (:4015), so
        /// the XPP property line (<c>ACCESS [ASSIGN] [CLASS] METHOD x</c>, ParseXppProperty :3850 is unreachable), <c>INLINE ACCESS|ASSIGN
        /// METHOD</c>, the file-level <c>ACCESS|ASSIGN METHOD C:x</c> (the ACCESS/ASSIGN branches of ParseXppMethodImplementation
        /// :4062-4066 are unreachable) and the file-level <c>CLASS METHOD C:x</c> give no entity: the line is a statement (with an Access
        /// block), the member before runs over it, and an implementation finds no declaration. The adapter builds the members
        /// (<see cref="IsUnreachableXppMember"/>).</item>
        /// <item>Q96: <c>EXPORTED</c> is its own token of the XPP lexer and ParseVisibilityAndModifiers (:750) knows only
        /// EXPORT, so an <c>EXPORTED:</c> line is no entity start, ParseXppVisibility never runs and the visibility of the section
        /// before it stays in force; the adapter gives Public (<see cref="IsExportedSectionVisibility"/>).</item>
        /// <item>Q13 (1) for the locals of an XPP declaration name: the first names of a multi-name METHOD line (<c>METHOD init, add</c>)
        /// end before they start (the span lines are Q13), and the old dump's ParseLocals reads that interval (the lines of other
        /// members); the new declaration has no locals.</item>
        /// <item>Q97: ParseXppMethodInLine returns NULL when a modifier other than CLASS/STATIC follows INLINE (<c>INLINE NEW METHOD
        /// ToString()</c>, :4015); the entity loop parses the line again from that modifier, a METHOD declaration
        /// <c>ToString_declaration</c>; the member before ends in front of it. The adapter builds the inline method
        /// (<see cref="IsInlineModifierMethod"/>).</item>
        /// </list>
        /// </summary>
        private static string XppQuirk(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (!string.Equals(file.NewFile.Dialect, "XPP", StringComparison.OrdinalIgnoreCase))
            {
                return null;
            }
            if (IsUnreachableXppMember(d, file, facts)) return Q95;
            if (IsInlineModifierMethod(d, file, facts)) return Q97;
            if (IsCoreClassMethodInXppFile(d, file)) return Q94;
            if (IsExportedSectionVisibility(d, file, facts)) return Q96;
            if (d.Area == IdeArea.Locals && (d.Rule == DiffRule.MissingInNew || d.Rule == DiffRule.ExtraInNew)
                && facts.Has(Fact.OldStopBeforeStart, d) && (IdeLookup.EntityKeyOf(d) ?? "").EndsWith(XppDeclarationSuffix + "|0", StringComparison.Ordinal))
            {
                return Q13;
            }
            return null;
        }

        private const string XppDeclarationSuffix = "_declaration";

        /// <summary>The XPP member lines XsParser never reaches (Q95): an accessor word before METHOD, after an optional INLINE.</summary>
        private static readonly Regex XppAccessorMethodLine = new Regex(@"^\s*(?:INLINE\s+)?(?=(?:(?:CLASS|STATIC)\s+)*(?:ACCESS|ASSIGN)\b)(?:(?:ACCESS|ASSIGN|CLASS|STATIC)\s+)+METHOD\b",
            RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>A <c>CLASS METHOD</c> line (Q95 at file level only: inside the class body XsParser reads it as a declaration).</summary>
        private static readonly Regex XppClassMethodLine = new Regex(@"^\s*CLASS\s+METHOD\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>INLINE followed by a modifier other than CLASS/STATIC before METHOD (Q97).</summary>
        private static readonly Regex XppInlineModifierLine = new Regex(@"^\s*INLINE\s+(?!(?:CLASS|STATIC|METHOD|ACCESS|ASSIGN)\b)[A-Za-z_]\w*\s+(?:[A-Za-z_]\w*\s+)*?METHOD\b",
            RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>An XPP visibility line (<c>EXPORTED:</c>, <c>HIDDEN:</c>, ...); group 1 the word.</summary>
        private static readonly Regex XppVisibilityLine = new Regex(@"^\s*(EXPORTED|EXPORT|HIDDEN|PROTECTED|PRIVATE|PUBLIC|INTERNAL)\s*:(?!=)",
            RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>The new type entity that is the parent of <paramref name="key"/> (null for a global entity).</summary>
        private static IdeEntity NewParentType(FileContext file, string key) => file.New.Get(file.New.ParentKey(key));

        private static bool IsXppClass(IdeEntity type) => type != null && type.Kind == "Class" && type.ClassType == "XPP";

        /// <summary>
        /// Q95: the new entity <paramref name="key"/> is a member of an XPP class on a line XsParser never reads as an entity
        /// (<see cref="XppQuirk"/>): an accessor METHOD line, or a <c>CLASS METHOD</c> line behind the class; and no old entity starts on
        /// that line.
        /// </summary>
        private static bool IsUnreachableXppEntity(string key, FileContext file, OldFacts facts)
        {
            var n = file.New.Get(key);
            var type = NewParentType(file, key);
            if (n?.Span == null || !IsXppClass(type) || type.Span == null || file.Old.Get(key) != null)
            {
                return false;
            }
            var line = facts.LineText(n.Span.StartLine) ?? "";
            bool unreachable = XppAccessorMethodLine.IsMatch(line) || (XppClassMethodLine.IsMatch(line) && n.Span.Start > type.Span.Stop);
            return unreachable && !file.OldFile.Entities.Exists(o => o.Span != null && o.Span.StartLine == n.Span.StartLine);
        }

        /// <summary>
        /// Q95 (<see cref="XppQuirk"/>): an Entities ExtraInNew of such a member (<see cref="IsUnreachableXppEntity"/>) and the Locals
        /// of its body; a Blocks MissingInNew of an old block on such a line; a span end diff of the entity in front of such a member,
        /// whose old end runs over the member's start; and the empty old Modifiers of an implementation whose declaration is such a
        /// member (the class has no <c>name_declaration</c> for XsParser).
        /// </summary>
        private static bool IsUnreachableXppMember(IdeDiff d, FileContext file, OldFacts facts)
        {
            switch (d.Area)
            {
                case IdeArea.Entities when d.Rule == DiffRule.ExtraInNew:
                    return IsUnreachableXppEntity(d.Key, file, facts);
                case IdeArea.Locals when d.Rule == DiffRule.ExtraInNew:
                    return IsUnreachableXppEntity(IdeLookup.EntityKeyOf(d), file, facts);
                case IdeArea.Blocks when d.Rule == DiffRule.MissingInNew:
                {
                    var u = IdeLookup.Block(file.OldFile, d.Key);
                    if (u?.Token == null || file.NewFile.Blocks.Exists(b => b.Token != null && b.Token.Start == u.Token.Start))
                    {
                        return false;
                    }
                    // the line is one of a new member XsParser does not see
                    return file.New.Keys.Exists(k => file.New.Get(k)?.Span?.StartLine == u.Token.Line && IsUnreachableXppEntity(k, file, facts));
                }
                case IdeArea.Entities when d.Rule == DiffRule.Value && d.Field != null && SpanEndFields.Contains(d.Field):
                {
                    var o = file.Old.Get(d.Key);
                    var nextKey = file.New.NextKey(d.Key);
                    var next = file.New.Get(nextKey);
                    return o?.Span != null && next?.Span != null && IsUnreachableXppEntity(nextKey, file, facts) && o.Span.Stop >= next.Span.Start;
                }
                case IdeArea.Entities when d.Rule == DiffRule.Value && d.Field == "modifiers" && string.IsNullOrEmpty(d.Old):
                {
                    var n = file.New.Get(d.Key);
                    var type = NewParentType(file, d.Key);
                    if (n?.Span == null || !IsXppClass(type) || type.Span == null || n.Span.Start <= type.Span.Stop)
                    {
                        return false;
                    }
                    var declaration = file.New.Keys.FirstOrDefault(k =>
                    {
                        var e = file.New.Get(k);
                        return e.Name == n.Name + XppDeclarationSuffix && (e.ParentPath ?? "") == (n.ParentPath ?? "");
                    });
                    return declaration != null && IsUnreachableXppEntity(declaration, file, facts);
                }
                default:
                    return false;
            }
        }

        /// <summary>
        /// Q97 (<see cref="XppQuirk"/>): the Entities MissingInNew of the old <c>name_declaration</c> on an <c>INLINE &lt;modifier&gt;
        /// METHOD</c> line of an XPP class, its ExtraInNew partner (the inline method of that name on the same line), the Locals of both,
        /// and a span end diff of the entity whose next old entity is such a declaration (it ends in front of it).
        /// </summary>
        private static bool IsInlineModifierMethod(IdeDiff d, FileContext file, OldFacts facts)
        {
            bool IsOldDeclaration(string key)
            {
                var o = file.Old.Get(key);
                return o?.Span != null && file.IsMissingEntity(key) && o.Kind == "Method" && (o.Name ?? "").EndsWith(XppDeclarationSuffix, StringComparison.Ordinal)
                    && XppInlineModifierLine.IsMatch(facts.LineText(o.Span.StartLine) ?? "");
            }
            bool IsNewInline(string key)
            {
                var n = file.New.Get(key);
                return n?.Span != null && file.IsExtraEntity(key) && IsXppClass(NewParentType(file, key))
                    && XppInlineModifierLine.IsMatch(facts.LineText(n.Span.StartLine) ?? "")
                    && file.OldFile.Entities.Exists(o => o.Span != null && o.Span.StartLine == n.Span.StartLine && o.Name == n.Name + XppDeclarationSuffix);
            }
            switch (d.Area)
            {
                case IdeArea.Entities when d.Rule == DiffRule.MissingInNew:
                    return IsOldDeclaration(d.Key);
                case IdeArea.Entities when d.Rule == DiffRule.ExtraInNew:
                    return IsNewInline(d.Key);
                case IdeArea.Locals when d.Rule == DiffRule.MissingInNew || d.Rule == DiffRule.ExtraInNew:
                    return IsOldDeclaration(IdeLookup.EntityKeyOf(d)) || IsNewInline(IdeLookup.EntityKeyOf(d));
                case IdeArea.Entities when d.Rule == DiffRule.Value && d.Field != null && SpanEndFields.Contains(d.Field):
                {
                    var o = file.Old.Get(d.Key);
                    var nextKey = file.Old.NextKey(d.Key);
                    var next = file.Old.Get(nextKey);
                    return o?.Span != null && next?.Span != null && IsOldDeclaration(nextKey) && o.Span.Stop < next.Span.Start;
                }
                default:
                    return false;
            }
        }

        /// <summary>
        /// Q94 (<see cref="XppQuirk"/>): a Method of a class that is no XPP class (a Core-style <c>CLASS ... END CLASS</c> in an XPP
        /// file): a modifiers Value diff with no old modifiers; or, the re-parented form, an Entities MissingInNew of an old Method under
        /// an XPP class whose ExtraInNew partner (same kind, name and start) is a member of a Core-style class, and the Locals of both.
        /// </summary>
        private static bool IsCoreClassMethodInXppFile(IdeDiff d, FileContext file)
        {
            bool IsCoreMember(string key)
            {
                var type = NewParentType(file, key);
                return type != null && type.Kind == "Class" && type.ClassType != "XPP";
            }
            bool IsReparented(string oldKey)
            {
                var o = file.Old.Get(oldKey);
                if (o?.Span == null || o.Kind != "Method" || !file.IsMissingEntity(oldKey) || !IsXppClass(file.Old.Get(file.Old.ParentKey(oldKey))))
                {
                    return false;
                }
                return file.New.KeysAt(o.Span.Start).Any(k => file.IsExtraEntity(k) && file.New.Get(k).Kind == "Method" && file.New.Get(k).Name == o.Name && IsCoreMember(k));
            }
            bool IsPartner(string newKey)
            {
                var n = file.New.Get(newKey);
                return n?.Span != null && file.IsExtraEntity(newKey) && n.Kind == "Method" && IsCoreMember(newKey)
                    && file.Old.KeysAt(n.Span.Start).Any(IsReparented);
            }
            switch (d.Area)
            {
                case IdeArea.Entities when d.Rule == DiffRule.Value && d.Field == "modifiers":
                    return string.IsNullOrEmpty(d.Old) && IdeLookup.KindOf(d) == "Method" && IsCoreMember(d.Key) && file.Old.Get(d.Key) != null;
                case IdeArea.Entities when d.Rule == DiffRule.MissingInNew:
                    return IsReparented(d.Key);
                case IdeArea.Entities when d.Rule == DiffRule.ExtraInNew:
                    return IsPartner(d.Key);
                case IdeArea.Locals when d.Rule == DiffRule.MissingInNew || d.Rule == DiffRule.ExtraInNew:
                    return IsReparented(IdeLookup.EntityKeyOf(d)) || IsPartner(IdeLookup.EntityKeyOf(d));
                default:
                    return false;
            }
        }

        /// <summary>
        /// Q96 (<see cref="XppQuirk"/>): a modifiers or sourceCode Value diff of a member of an XPP class whose declaration (the member
        /// itself when it lies in the class body, else the class's <c>name_declaration</c>) stands in an <c>EXPORTED:</c> section (the
        /// nearest visibility line above it in the class), with Public on the new side (modifiers contain Public, the sourceCode starts
        /// with <c>PUBLIC : </c> where the old one starts with another visibility).
        /// </summary>
        private static bool IsExportedSectionVisibility(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value || (d.Field != "modifiers" && d.Field != "sourceCode") || d.New == null)
            {
                return false;
            }
            if (d.Field == "modifiers" ? !SplitList(d.New).Contains("Public")
                : !d.New.StartsWith("PUBLIC : ", StringComparison.Ordinal) || d.Old == null || !Regex.IsMatch(d.Old, @"^[A-Z]+ : ") || d.Old.Substring(d.Old.IndexOf(" : ", StringComparison.Ordinal)) != d.New.Substring(6))
            {
                return false;
            }
            var n = file.New.Get(d.Key);
            var type = NewParentType(file, d.Key);
            if (n?.Span == null || !IsXppClass(type) || type.Span == null)
            {
                return false;
            }
            var declaration = n;
            if (n.Span.Start > type.Span.Stop)
            {
                declaration = file.NewFile.Entities.Find(e => e.Name == n.Name + XppDeclarationSuffix && (e.ParentPath ?? "") == (n.ParentPath ?? "") && e.Span != null);
                if (declaration == null)
                {
                    return false;
                }
            }
            for (int line = declaration.Span.StartLine - 1; line > type.Span.StartLine; line--)
            {
                var m = XppVisibilityLine.Match(facts.LineText(line) ?? "");
                if (m.Success)
                {
                    return string.Equals(m.Groups[1].Value, "EXPORTED", StringComparison.OrdinalIgnoreCase);
                }
            }
            return false;
        }

        // ---- the FoxPro class quirks (FoxPro files only) ----

        /// <summary>
        /// The FoxPro class quirks, in a FoxPro file only (null otherwise; XsParser.prg #region FoxPro class
        /// definitions):
        /// <list type="bullet">
        /// <item>Q102: ParseFoxMethod (:3534) checks FUNCTION/PROCEDURE with ParseFuncProcType, which only looks at La1 (:2663), so
        /// ParseSignature starts at that keyword and reads no name: every method of a FoxPro class is a Method named "" without
        /// parameters, type parameters and type, SourceCode only the attribute and modifier text, and the _ACCESS / _ASSIGN check
        /// (:3566-3574) never fires. The adapter builds the named Method / Access / Assign (<see cref="IsNamelessFoxMethod"/>).</item>
        /// <item>Q103: ParseFoxClass reads the AS type (:3502) and never stores it: BaseTypeName null; the adapter has it.</item>
        /// <item>Q104: ParseFoxFields builds an initialised field line from the name and the expression (:3650-3666) and stops there: an
        /// <c>AS type</c> behind the expression is lost (TypeName USUAL, SourceCode without the AS clause); the adapter has the type.</item>
        /// <item>Q105: ParseFoxFields parses the modifiers behind ADD OBJECT (:3700) but builds the member with those in front of ADD:
        /// <c>ADD OBJECT PROTECTED o AS T</c> is Public; the adapter gives the member its own visibility.</item>
        /// <item>Q106: XsParser builds no entity for a DIMENSION line of a FoxPro class (its DIMENSION branch :3625 gives none for the
        /// bracket and the parenthesis form, with and without the standard header), so the member before runs over it; the adapter
        /// builds the ARRAY field the branch intends (<see cref="IsFoxDimensionField"/>).</item>
        /// <item>Q107: a dotted field line (<c>oChild.Name = "x"</c>, a property of a contained object) and an array element
        /// line (<c>aList[1] = "x"</c>) declare no member; ParseFoxFields builds a Field named by the first identifier there, the adapter
        /// none.</item>
        /// <item>Q108: a typed line (<c>name AS T</c>) or a FIELD line in a method body ends the body and is a member of the
        /// class, as in ANTLR; XsParser keeps it in the method (a FIELD line is a local of it). The adapter builds the class
        /// member.</item>
        /// <item>Q34 with FoxPro comments: the leading trivia XsParser puts in front of CustomAttributes may hold <c>*</c> and <c>&amp;&amp;</c>
        /// comment lines.</item>
        /// <item>Locals (<see cref="FoxLocalsQuirk"/>): Q102 only for the key-only locals of a nameless method pair, and
        /// Q109, the FoxPro declaration lines XsParser stops reading (LPARAMETERS, PARAMETERS, MEMVAR, PRIVATE, PUBLIC, LOCAL, DIMENSION,
        /// DECLARE).</item>
        /// <item>Q110: XsParser builds no entity for a FoxPro DLL declaration (<c>DECLARE [type] name IN dll
        /// ...</c>, XSharp.g4 foxdll; its entity DECLARE branch :915 only ignores DECLARE ACCESS / ASSIGN / METHOD, its statement branch reads
        /// the line as an array declaration), so the entity before runs over it and a file of DLL lines only has XsParser's (Global Scope)
        /// entity; the adapter builds the VODLL a <c>_DLL FUNCTION</c> line gives (<see cref="IsFoxDllDiff"/>).</item>
        /// <item>Q112 (C976): XsParser's IsId (:1397) takes the FoxPro soft keywords of IsKeywordFox (:4263), which
        /// lacks THISFORM, so a member or local named ThisForm is not built; the new side has it (<see cref="IsThisFormName"/>).</item>
        /// <item>Q73 widened (CommandTests <c>CLEAR CLASS xyz</c>): the mechanism of Q73 (COPY STRUCTURE) for any
        /// command word of the FoxPro standard header in front of an entity keyword: the entity loop skips the UDC_KEYWORD tokens at the
        /// start of a line (ParseUdcTokens :190, :682, which stops only at a formatting keyword) and IsStartOfEntity sees the keyword behind
        /// them, so <c>CLEAR CLASS name</c> becomes a Class entity in a method body and ends the method there
        /// (<see cref="IsUdcCommandEntityDiff"/>; also the blockTokens of that method).</item>
        /// <item>Q113 (R920): a string literal continued with ';' over several lines (<c>"abc ;</c> / <c>def"</c>):
        /// the line numbers of the old side behind it are too low by the continued line breaks (the old token lines do not count the
        /// breaks inside the one string token; the offsets are right). <see cref="IsContinuedStringLineShift"/>.</item>
        /// <item>Q114 (SetDateCommandTests): the <c>id AS type</c> branch of ParseForLocalDeclaration for <c>FOREACH x AS T[] IN</c>
        /// (:2936-2942) never sets IsArray (the LOCAL branch :3237-3239 does for a type ending in ']'); the new side marks the array
        /// (<see cref="IsForeachArrayLocal"/>).</item>
        /// </list>
        /// </summary>
        private static string FoxQuirk(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (!string.Equals(file.NewFile.Dialect, "FoxPro", StringComparison.OrdinalIgnoreCase))
            {
                return null;
            }
            if (IsFoxDllDiff(d, file)) return Q110;
            if (IsFoxMainProgramDiff(d, file)) return Q116;
            if (IsThisFormName(d, file)) return Q112;
            if (IsUdcCommandEntityDiff(d, file, facts)) return Q73;
            if (IsContinuedStringLineShift(d, facts)) return Q113;
            if (IsForeachArrayLocal(d, file, facts)) return Q114;
            if (IsMethodBodyLineMember(d, file, facts)) return Q108;
            if (d.Area == IdeArea.Locals) return FoxLocalsQuirk(d, file, facts);
            if (IsNamelessFoxMethod(d, file)) return Q102;
            if (IsFoxDimensionField(d, file)) return Q106;
            if (IsFoxNonDeclarationField(d, file, facts)) return Q107;
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value)
            {
                return null;
            }
            var n = file.New.Get(d.Key);
            if (n == null)
            {
                return null;
            }
            if (d.Field == "baseTypeName" && string.IsNullOrEmpty(d.Old) && !string.IsNullOrEmpty(d.New) && IsFoxClass(n)) return Q103;
            if (n.Kind == "Field" && IsFoxClass(NewParentType(file, d.Key)))
            {
                var source = n.SourceCode ?? "";
                if ((d.Field == "typeName" || d.Field == "sourceCode") && n.Value != null && IsTypedFoxFieldLine(source, n.TypeName)
                    && (d.Field == "typeName" ? d.Old == UsualTypeName
                        : d.Old != null && Regex.IsMatch(source, "^" + Regex.Escape(d.Old) + @"\s+AS\s+" + Regex.Escape(n.TypeName) + @"\s*$",
                            RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)))
                {
                    return Q104;
                }
                if (d.Field == "modifiers" && d.Old == "Public" && FoxAddObjectLine.IsMatch(source)) return Q105;
            }
            if (d.Field == "customAttributes" && d.Old != null && d.New != null && d.Old.EndsWith(d.New, StringComparison.Ordinal)
                && IsTriviaPrefix(d.Old.Substring(0, d.Old.Length - d.New.Length), foxComments: true))
            {
                return Q34;
            }
            return null;
        }

        /// <summary>XLiterals.UsualType.</summary>
        private const string UsualTypeName = "USUAL";

        /// <summary>An ADD OBJECT line (behind attribute lists).</summary>
        private static readonly Regex FoxAddObjectLine = new Regex(@"^\s*(?:\[[^\]]*\]\s*)*ADD\s+OBJECT\s", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>A DIMENSION line (behind attribute lists).</summary>
        private static readonly Regex FoxDimensionLine = new Regex(@"^\s*(?:\[[^\]]*\]\s*)*DIMENSION\s", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// The SourceCode of an initialised field line that ends with the AS clause of the entity's own TypeName (Q104), so that an
        /// " AS " inside the expression (a string literal) does not count.
        /// </summary>
        private static bool IsTypedFoxFieldLine(string source, string typeName)
            => !string.IsNullOrEmpty(typeName) && typeName != UsualTypeName && source.Contains("=")
                && Regex.IsMatch(source, @"\sAS\s+" + Regex.Escape(typeName) + @"\s*$", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>A FIELD line (behind attribute lists and modifiers).</summary>
        private static readonly Regex FoxFieldKeywordLine = new Regex(@"^\s*(?:\[[^\]]*\]\s*)*(?:\w+\s+)*?FIELD\s", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// The new Field <paramref name="n"/> comes from a line that ends a FoxPro method body: a FIELD line, or a
        /// class variable line with an AS type (no Value, SourceCode ending with " AS " and its TypeName).
        /// </summary>
        private static bool IsBodyEndingFieldLine(IdeEntity n)
        {
            var source = n.SourceCode ?? "";
            if (FoxFieldKeywordLine.IsMatch(source))
            {
                return true;
            }
            return n.Value == null && !string.IsNullOrEmpty(n.TypeName) && n.TypeName != UsualTypeName
                && Regex.IsMatch(source, @"\sAS\s+" + Regex.Escape(n.TypeName) + @"\s*$", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        }

        private static bool IsFoxClass(IdeEntity type) => type != null && type.Kind == "Class" && type.ClassType == "FoxPro";

        /// <summary>The old type entity that is the parent of <paramref name="key"/> (null for a global entity).</summary>
        private static IdeEntity OldParentType(FileContext file, string key) => file.Old.Get(file.Old.ParentKey(key));

        private static bool IsMethodKind(string kind) => kind == "Method" || kind == "Access" || kind == "Assign";

        /// <summary>
        /// Q102 (<see cref="FoxQuirk"/>): the Entities MissingInNew of an old Method named "" in a FoxPro class, its ExtraInNew partner (a
        /// Method, Access or Assign of a FoxPro class that starts where it starts). Their locals: see <see cref="FoxLocalsQuirk"/> (only
        /// the key-only ones).
        /// </summary>
        private static bool IsNamelessFoxMethod(IdeDiff d, FileContext file)
        {
            bool IsOld(string key)
            {
                var o = file.Old.Get(key);
                return o?.Span != null && o.Kind == "Method" && string.IsNullOrEmpty(o.Name) && file.IsMissingEntity(key) && IsFoxClass(OldParentType(file, key));
            }
            bool IsNew(string key)
            {
                var n = file.New.Get(key);
                return n?.Span != null && IsMethodKind(n.Kind) && file.IsExtraEntity(key) && IsFoxClass(NewParentType(file, key))
                    && file.Old.KeysAt(n.Span.Start).Any(IsOld);
            }
            switch (d.Area)
            {
                case IdeArea.Entities when d.Rule == DiffRule.MissingInNew:
                    return IsOld(d.Key);
                case IdeArea.Entities when d.Rule == DiffRule.ExtraInNew:
                    return IsNew(d.Key);
                default:
                    return false;
            }
        }

        /// <summary>
        /// The partner of the owner of a Locals diff when that owner is one half of a Q102 pair (the old
        /// nameless Method of a FoxPro class and the new Method, Access or Assign that starts where it starts), as (old owner key, new owner
        /// key); null otherwise.
        /// </summary>
        private static (string Old, string New)? NamelessFoxMethodPair(string owner, FileContext file)
        {
            if (owner == null)
            {
                return null;
            }
            var o = file.Old.Get(owner);
            if (o?.Span != null && o.Kind == "Method" && string.IsNullOrEmpty(o.Name) && file.IsMissingEntity(owner) && IsFoxClass(OldParentType(file, owner)))
            {
                var partner = file.New.KeysAt(o.Span.Start).FirstOrDefault(k => IsMethodKind(file.New.Get(k)?.Kind) && file.IsExtraEntity(k)
                    && IsFoxClass(NewParentType(file, k)));
                return partner == null ? ((string, string)?)null : (owner, partner);
            }
            var n = file.New.Get(owner);
            if (n?.Span != null && IsMethodKind(n.Kind) && file.IsExtraEntity(owner) && IsFoxClass(NewParentType(file, owner)))
            {
                var partner = file.Old.KeysAt(n.Span.Start).FirstOrDefault(k =>
                {
                    var p = file.Old.Get(k);
                    return p?.Span != null && p.Kind == "Method" && string.IsNullOrEmpty(p.Name) && file.IsMissingEntity(k) && IsFoxClass(OldParentType(file, k));
                });
                return partner == null ? ((string, string)?)null : (partner, owner);
            }
            return null;
        }

        /// <summary>
        /// The quirks of a Locals diff in a FoxPro file, null when none applies:
        /// <list type="bullet">
        /// <item>Q102, key-only: a Locals MissingInNew of the old nameless method or ExtraInNew of its new partner
        /// (<see cref="NamelessFoxMethodPair"/>) whose partner method has the local of the same name and occurrence with the same values (name,
        /// type, kind, IsArray, expression, span): only the owner key differs. With other values the local is compared field by field
        /// (<see cref="FoxLocalValueQuirk"/>): Q109 when every differing field is a Q109 value difference, otherwise no cause, so a real
        /// local mismatch shows up; a local without a partner local is judged as a lone ExtraInNew / MissingInNew.</item>
        /// <item>Q109 (<see cref="IsBehindFoxDeclarationStop"/>, <see cref="FoxLocalValueQuirk"/>).</item>
        /// </list>
        /// </summary>
        private static string FoxLocalsQuirk(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Locals)
            {
                return null;
            }
            var owner = IdeLookup.EntityKeyOf(d);
            var pair = NamelessFoxMethodPair(owner, file);
            if (pair != null && (d.Rule == DiffRule.MissingInNew || d.Rule == DiffRule.ExtraInNew))
            {
                var suffix = d.Key.Substring(owner.Length);
                var o = IdeLookup.Local(file.OldFile, pair.Value.Old + suffix);
                var n = IdeLookup.Local(file.NewFile, pair.Value.New + suffix);
                if (o != null && n != null)
                {
                    var fields = LocalFieldDiffs(o, n);
                    if (fields.Count == 0)
                    {
                        return Q102;
                    }
                    return fields.All(f => FoxLocalValueQuirk(f, o, n, facts) != null) ? Q109 : null;
                }
                if (d.Rule == DiffRule.ExtraInNew && n != null && IsBehindFoxDeclarationStop(n, facts))
                {
                    return Q109;
                }
                return null;
            }
            switch (d.Rule)
            {
                case DiffRule.ExtraInNew:
                {
                    var n = IdeLookup.Local(file.NewFile, d.Key);
                    return n != null && IsBehindFoxDeclarationStop(n, facts) ? Q109 : null;
                }
                case DiffRule.Value when d.Field != null:
                {
                    var o = IdeLookup.Local(file.OldFile, d.Key);
                    var n = IdeLookup.Local(file.NewFile, d.Key);
                    return o != null && n != null ? FoxLocalValueQuirk(d.Field, o, n, facts) : null;
                }
                default:
                    return null;
            }
        }

        /// <summary>
        /// The compared fields of two locals that differ, named as the comparer names them (IdeComparer.CompareLocals), less the differences
        /// that the generic allowlist entries take for a local compared under one key: span.start, span.stop (Q10) and span.startLine,
        /// span.endLine (Q17) one more on the old side.
        /// </summary>
        private static List<string> LocalFieldDiffs(IdeLocal o, IdeLocal n)
        {
            static bool Differs(int old, int nu) => old != nu && old != nu + 1;
            var fields = new List<string>();
            if ((o.Name ?? "") != (n.Name ?? "")) fields.Add("name");
            if ((o.TypeName ?? "") != (n.TypeName ?? "")) fields.Add("typeName");
            if ((o.LocalKind ?? "") != (n.LocalKind ?? "")) fields.Add("localKind");
            if (o.IsArray != n.IsArray) fields.Add("isArray");
            if ((o.Expression ?? "") != (n.Expression ?? "")) fields.Add("expression");
            if (o.Span == null || n.Span == null)
            {
                if (o.Span != n.Span) fields.Add("span");
                return fields;
            }
            if (Differs(o.Span.StartLine, n.Span.StartLine)) fields.Add("span.startLine");
            if (o.Span.StartColumn != n.Span.StartColumn) fields.Add("span.startColumn");
            if (Differs(o.Span.EndLine, n.Span.EndLine)) fields.Add("span.endLine");
            if (o.Span.EndColumn != n.Span.EndColumn) fields.Add("span.endColumn");
            if (Differs(o.Span.Start, n.Span.Start)) fields.Add("span.start");
            if (Differs(o.Span.Stop, n.Span.Stop)) fields.Add("span.stop");
            return fields;
        }

        /// <summary>A FoxPro declaration line: its keyword (group 1) and the text behind it (group 2).</summary>
        private static readonly Regex FoxDeclarationLine = new Regex(@"^\s*(LPARAMETERS|PARAMETERS|MEMVAR|PRIVATE|PUBLIC|LOCAL|DIMENSION|DECLARE)\b(.*)$",
            RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q109: the new local <paramref name="n"/> is declared on a FoxPro declaration line (<see cref="FoxDeclarationLine"/>) behind a token at
        /// which XsParser stops reading that line, or its own name carries one. XsParser.ParseStatement reads LPARAMETERS, PARAMETERS and MEMVAR
        /// with ParseMemvarDeclarationStatement (plain names only: ParseIdentifier, then Expect(COMMA)), PRIVATE and PUBLIC with
        /// ParseMemvarAllocationStatement / ParseXBaseVar (ParseArraySub reads '[' dims only, no AS clause; PRIVATE and PUBLIC are taken as
        /// modifiers, so ARRAY behind PUBLIC is no ID and the line declares nothing), LOCAL [ARRAY] with ParseDeclarationStatement /
        /// ParseLocalVar ('[' dims only), DIMENSION and DECLARE with ParseFoxProDim / ParseDimensionVar (ParseIdentifier reads no '&amp;', no
        /// member expression); IsId and ParseIdentifier take no FOX_M, so an M. prefix stops every one of them. The stops, by keyword: the name
        /// lists AS, an assignment, '&amp;', M., a '(' or '[' behind a name; PRIVATE and PUBLIC AS, '&amp;', M., ARRAY (behind PUBLIC) and a '('
        /// behind a declared name; LOCAL M. and a '(' behind a declared name; DIMENSION and DECLARE '&amp;', M. and a dotted array name. The
        /// adapter declares the names behind the stop. Only one-sided new locals reach this rule.
        /// </summary>
        private static bool IsBehindFoxDeclarationStop(IdeLocal n, OldFacts facts)
        {
            if (n.Span == null || string.IsNullOrEmpty(n.Name))
            {
                return false;
            }
            var match = FoxDeclarationLine.Match(facts.LineText(n.Span.StartLine) ?? "");
            if (!match.Success)
            {
                return false;
            }
            var keyword = match.Groups[1].Value.ToUpperInvariant();
            var rest = match.Groups[2].Value;
            var name = Regex.Match(rest, @"(?<![\w.&])&?(?:M\.)?" + Regex.Escape(n.Name) + @"(?!\w)", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
            if (!name.Success)
            {
                return false;
            }
            var front = rest.Substring(0, name.Index + name.Length);
            const RegexOptions options = RegexOptions.IgnoreCase | RegexOptions.CultureInvariant;
            bool mPrefix = Regex.IsMatch(front, @"(?<![\w.])M\.", options);
            bool amp = front.Contains("&");
            bool parenDims = Regex.IsMatch(front, @"(?:^\s*(?:ARRAY\s+)?|,)\s*&?(?:M\.)?\w+\s*\(", options);
            switch (keyword)
            {
                case "LPARAMETERS":
                case "PARAMETERS":
                case "MEMVAR":
                    return mPrefix || amp || Regex.IsMatch(front, @"\bAS\b|:?=|(?:^|,)\s*(?:M\.)?\w+\s*[\[(]", options);
                case "PRIVATE":
                case "PUBLIC":
                    // ParseXBaseVar reads a '&' behind a comma; only a first '&' is no ID behind the PRIVATE / PUBLIC modifier
                    return mPrefix || parenDims || Regex.IsMatch(front, @"\bAS\b", options)
                        || Regex.IsMatch(rest, keyword == "PUBLIC" ? @"^\s*(&|ARRAY\b)" : @"^\s*&", options);
                case "LOCAL":
                    return mPrefix || parenDims;
                default:
                    return mPrefix || amp || Regex.IsMatch(front, @"(?:^|,)\s*[\w.]*\.\w+\s*[\[(]", options);
            }
        }

        /// <summary>
        /// Q109, a Values diff of a local XsParser builds on a line where it stops (<see cref="IsBehindFoxDeclarationStop"/>): the typed
        /// LPARAMETERS parameter (typeName: old USUAL, new the AS type of that name on the line; XsParser stops at the AS) and the shared span
        /// of an LPARAMETERS / PARAMETERS / MEMVAR line, which XsParser ends at the last name it read (span.endLine / endColumn / stop: same
        /// start column and line count, the new end further right, and the old end line holds a stop at or behind the old end column: AS,
        /// an assignment, '&amp;', M. or a '(' / '[' behind a name). Null for any other field or line.
        /// </summary>
        private static string FoxLocalValueQuirk(string field, IdeLocal o, IdeLocal n, OldFacts facts)
        {
            if (o.Span == null || n.Span == null || !string.Equals(o.Name, n.Name, StringComparison.OrdinalIgnoreCase))
            {
                return null;
            }
            var match = FoxDeclarationLine.Match(facts.LineText(n.Span.StartLine) ?? "");
            if (!match.Success || !Regex.IsMatch(match.Groups[1].Value, "^(LPARAMETERS|PARAMETERS|MEMVAR)$", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant))
            {
                return null;
            }
            const RegexOptions options = RegexOptions.IgnoreCase | RegexOptions.CultureInvariant;
            switch (field)
            {
                case "typeName":
                    return o.TypeName == UsualTypeName && match.Groups[1].Value.Equals("LPARAMETERS", StringComparison.OrdinalIgnoreCase)
                        && Regex.IsMatch(match.Groups[2].Value, @"(?<![\w.])(?:M\.)?" + Regex.Escape(n.Name) + @"\s+AS\s+" + Regex.Escape(n.TypeName ?? "") + @"\b", options)
                        ? Q109 : null;
                case "span.endLine":
                case "span.endColumn":
                case "span.stop":
                {
                    // the same start (column; the offsets and lines may carry the Q10 / Q17 shifts) and the new end further right
                    if (o.Span.StartColumn != n.Span.StartColumn || o.Span.EndLine - o.Span.StartLine != n.Span.EndLine - n.Span.StartLine
                        || o.Span.EndColumn >= n.Span.EndColumn)
                    {
                        return null;
                    }
                    // the stop XsParser ended at: on the old end line (counted from the new start line, free of the Q17 shift), from the old end
                    // column (inclusive) on
                    var endLine = facts.LineText(n.Span.StartLine + (o.Span.EndLine - o.Span.StartLine)) ?? "";
                    var behind = o.Span.EndColumn < endLine.Length ? endLine.Substring(o.Span.EndColumn) : "";
                    return Regex.IsMatch(behind, @"\bAS\b|:?=|&|(?<![\w.])M\.|\w\s*[\[(]", options) ? Q109 : null;
                }
                default:
                    return null;
            }
        }

        /// <summary>A FoxPro DLL declaration line: DECLARE behind attribute lists and modifiers, not DECLARE ACCESS / ASSIGN / METHOD.</summary>
        private static readonly Regex FoxDllLine = new Regex(@"^\s*(?:\[[^\]]*\]\s*)*(?:\w+\s+)*?DECLARE\s+(?!(?:ACCESS|ASSIGN|METHOD)\b)",
            RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q110 (<see cref="FoxQuirk"/>): the new entity <paramref name="key"/> is the VODLL of a FoxPro DLL declaration line (SourceCode
        /// <see cref="FoxDllLine"/>) and no old entity starts where it starts (XsParser's (Global Scope) entity of a file without entities
        /// may: it starts at the first token).
        /// </summary>
        private static bool IsNewFoxDll(string key, FileContext file)
        {
            var n = key == null ? null : file.New.Get(key);
            return n?.Span != null && n.Kind == "VODLL" && FoxDllLine.IsMatch(n.SourceCode ?? "")
                && !file.Old.KeysAt(n.Span.Start).Any(k => k != GlobalScopeKey);
        }

        /// <summary>The key of XsParser's (Global Scope) Namespace entity of a file without entities.</summary>
        private const string GlobalScopeKey = "|Namespace|(Global Scope)|0";

        /// <summary>
        /// Q110 (<see cref="FoxQuirk"/>): an Entities ExtraInNew of a FoxPro DLL declaration (<see cref="IsNewFoxDll"/>); the Entities MissingInNew
        /// of XsParser's (Global Scope) entity when it is the only old entity and every new entity is such a declaration; a span end diff of
        /// an old entity whose end runs over the start of the new DLL declaration that follows its new partner.
        /// </summary>
        private static bool IsFoxDllDiff(IdeDiff d, FileContext file)
        {
            if (d.Area != IdeArea.Entities)
            {
                return false;
            }
            switch (d.Rule)
            {
                case DiffRule.ExtraInNew:
                    return IsNewFoxDll(d.Key, file);
                case DiffRule.MissingInNew:
                    return d.Key == GlobalScopeKey && file.OldFile.Entities.Count == 1 && file.New.Keys.Count > 0
                        && file.New.Keys.All(k => IsNewFoxDll(k, file));
                case DiffRule.Value when d.Field != null && SpanEndFields.Contains(d.Field):
                {
                    // the old end runs over the DLL line and stops in front of the next old entity behind it (bounded,
                    // so an end that runs over another old entity has another cause)
                    var o = file.Old.Get(d.Key);
                    var nextKey = file.New.NextKey(d.Key);
                    if (o?.Span == null || !IsNewFoxDll(nextKey, file))
                    {
                        return false;
                    }
                    int dllStart = file.New.Get(nextKey).Span.Start;
                    var oldBehind = file.OldFile.Entities.Where(e => e.Span != null && e.Span.Start >= dllStart).Select(e => e.Span.Start);
                    return o.Span.Stop >= dllStart && (!oldBehind.Any() || o.Span.Stop < oldBehind.Min());
                }
                default:
                    return false;
            }
        }

        /// <summary>
        /// Q112 (<see cref="FoxQuirk"/>): an Entities or Locals ExtraInNew of an element named ThisForm (any case) with no old element of
        /// that area at its start.
        /// </summary>
        private static bool IsThisFormName(IdeDiff d, FileContext file)
        {
            if (d.Rule != DiffRule.ExtraInNew)
            {
                return false;
            }
            switch (d.Area)
            {
                case IdeArea.Entities:
                {
                    var n = file.New.Get(d.Key);
                    return n?.Span != null && string.Equals(n.Name, "ThisForm", StringComparison.OrdinalIgnoreCase) && !file.Old.KeysAt(n.Span.Start).Any();
                }
                case IdeArea.Locals:
                {
                    var local = IdeLookup.Local(file.NewFile, d.Key);
                    return local != null && string.Equals(local.Name, "ThisForm", StringComparison.OrdinalIgnoreCase);
                }
                default:
                    return false;
            }
        }

        /// <summary>
        /// Q73 widened: the old entity <paramref name="key"/> starts on a line whose first word is a command word of the FoxPro standard header
        /// followed by the entity's keyword (<c>CLEAR CLASS xyz</c>) and no new entity starts where it starts.
        /// </summary>
        private static bool IsUdcCommandEntity(string key, FileContext file, OldFacts facts)
        {
            var o = key == null ? null : file.Old.Get(key);
            if (o?.Span == null || file.New.KeysAt(o.Span.Start).Any())
            {
                return false;
            }
            var m = UdcCommandEntityLine.Match(facts.LineText(o.Span.StartLine) ?? "");
            return m.Success && string.Equals(m.Groups[2].Value, o.Kind, StringComparison.OrdinalIgnoreCase)
                && XsIdeAdapter.IsStandardHeaderCommandWord(m.Groups[1].Value, "FoxPro");
        }

        /// <summary>A line: a word, then the entity keyword (group 2) and a name.</summary>
        private static readonly Regex UdcCommandEntityLine = new Regex(@"^\s*([A-Za-z_]\w*)\s+([A-Za-z_]\w*)\s+[A-Za-z_]\w*", RegexOptions.CultureInvariant);

        /// <summary>
        /// Q73 widened (<see cref="FoxQuirk"/>): the Entities MissingInNew of such an old entity (<see cref="IsUdcCommandEntity"/>), and a span end or
        /// blockTokens diff of the old entity in front of it (the old member ends at the command line, the new one runs to its END).
        /// </summary>
        private static bool IsUdcCommandEntityDiff(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Entities)
            {
                return false;
            }
            if (d.Rule == DiffRule.MissingInNew)
            {
                return IsUdcCommandEntity(d.Key, file, facts);
            }
            return d.Rule == DiffRule.Value && d.Field != null && (SpanEndFields.Contains(d.Field) || d.Field.StartsWith("blockTokens[", StringComparison.Ordinal))
                && IsUdcCommandEntity(file.Old.NextKey(d.Key), file, facts);
        }

        /// <summary>
        /// Q113 (<see cref="FoxQuirk"/>): a Value diff of a line field (span.startLine, span.endLine, a blockTokens or block token line,
        /// also of a parameter) whose New − Old is the number of line breaks inside string literals continued with ';' in front of the
        /// new line (<see cref="ContinuedStringBreaks"/>), and not 0.
        /// </summary>
        private static bool IsContinuedStringLineShift(IdeDiff d, OldFacts facts)
        {
            if (d.Rule != DiffRule.Value || d.Field == null || !(d.Field.EndsWith("Line", StringComparison.Ordinal) || d.Field.EndsWith(".line", StringComparison.Ordinal)))
            {
                return false;
            }
            if (!int.TryParse(d.Old, NumberStyles.Integer, CultureInfo.InvariantCulture, out int oldLine)
                || !int.TryParse(d.New, NumberStyles.Integer, CultureInfo.InvariantCulture, out int newLine) || newLine <= oldLine)
            {
                return false;
            }
            return ContinuedStringBreaks(facts, newLine) == newLine - oldLine;
        }

        /// <summary>
        /// The 0-based lines in front of <paramref name="beforeLine"/> that end inside a string literal ('"' or '\'') continued with ';'
        /// (only blanks and a // or &amp;&amp; comment behind the ';'). Comments outside strings (//, &amp;&amp;, a '*' line) end the scan of a
        /// line; a string that ends a line without ';' is closed there.
        /// </summary>
        private static int ContinuedStringBreaks(OldFacts facts, int beforeLine)
        {
            int count = 0;
            char delimiter = '\0';
            for (int line = 0; line < beforeLine; line++)
            {
                var text = (facts.LineText(line) ?? "").TrimEnd('\r', '\n');
                int i = 0;
                if (delimiter == '\0' && text.TrimStart().StartsWith("*", StringComparison.Ordinal))
                {
                    continue;
                }
                int continuation = -1;
                for (; i < text.Length; i++)
                {
                    char c = text[i];
                    if (delimiter != '\0')
                    {
                        if (c == delimiter)
                        {
                            delimiter = '\0';
                            continuation = -1;
                        }
                        else if (c == ';')
                        {
                            continuation = i;
                        }
                        continue;
                    }
                    if (c == '"' || c == '\'')
                    {
                        delimiter = c;
                    }
                    else if ((c == '/' || c == '&') && i + 1 < text.Length && text[i + 1] == c)
                    {
                        break;
                    }
                }
                if (delimiter == '\0')
                {
                    continue;
                }
                var behind = continuation < 0 ? null : text.Substring(continuation + 1).Trim();
                if (behind != null && (behind.Length == 0 || behind.StartsWith("//", StringComparison.Ordinal) || behind.StartsWith("&&", StringComparison.Ordinal)))
                {
                    count++;
                }
                else
                {
                    delimiter = '\0';
                }
            }
            return count;
        }

        /// <summary>A FOREACH header with an AS type that ends in ']' (group 1: the local's name).</summary>
        private static readonly Regex ForeachArrayLocalLine = new Regex(@"^\s*FOREACH\s+([A-Za-z_]\w*)\s+AS\s+[^;]*\]\s+IN\b",
            RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q114 (<see cref="FoxQuirk"/>): a Locals isArray Value diff, Old false and New true, of a local declared by a FOREACH header with
        /// an array type (<see cref="ForeachArrayLocalLine"/>).
        /// </summary>
        private static bool IsForeachArrayLocal(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Locals || d.Rule != DiffRule.Value || d.Field != "isArray" || d.Old != "false" || d.New != "true")
            {
                return false;
            }
            var local = IdeLookup.Local(file.NewFile, d.Key);
            if (local?.Span == null)
            {
                return false;
            }
            var m = ForeachArrayLocalLine.Match(facts.LineText(local.Span.StartLine) ?? "");
            return m.Success && string.Equals(m.Groups[1].Value, local.Name, StringComparison.OrdinalIgnoreCase);
        }

        /// <summary>
        /// Q116 (<see cref="FoxQuirk"/>): XsParser builds nothing for the FoxPro main program, the statements in front of the first
        /// entity, which the adapter makes a Function named after the file (EntityBuilder.AddFoxMainProgram; "main" without a file name):
        /// the Entities ExtraInNew of that Function, when it is the first new entity that is no pseudo-entity (an #include, #define or
        /// #command line in front of it is one), global, and no old entity starts where it starts, and the Locals
        /// ExtraInNew under its key (not other locals diffs under the same key).
        /// </summary>
        private static bool IsFoxMainProgramDiff(IdeDiff d, FileContext file)
        {
            if (d.Area is not (IdeArea.Entities or IdeArea.Locals) || d.Rule != DiffRule.ExtraInNew)
            {
                return false;
            }
            var main = file.NewFile.Entities.FirstOrDefault(e => !OldFacts.IsPseudoKind(e.Kind));
            var name = System.IO.Path.GetFileNameWithoutExtension(file.NewFile.Path ?? "");
            if (main == null || main.Kind != "Function" || main.ParentPath != null || main.Span == null
                || !string.Equals(main.Name, name.Length > 0 ? name : "main", StringComparison.OrdinalIgnoreCase)
                || file.Old.KeysAt(main.Span.Start).Any())
            {
                return false;
            }
            var key = IdeKeys.EntityKey(main, 0);
            return d.Area == IdeArea.Entities ? d.Key == key : d.Key.StartsWith(key + "|", StringComparison.Ordinal);
        }

        /// <summary>
        /// Q106 (<see cref="FoxQuirk"/>): the new entity <paramref name="key"/> is an ARRAY Field of a DIMENSION line in a FoxPro class
        /// and no old entity starts where it starts.
        /// </summary>
        private static bool IsNewFoxDimension(string key, FileContext file)
        {
            var n = file.New.Get(key);
            return n?.Span != null && n.Kind == "Field" && n.TypeName == "ARRAY" && FoxDimensionLine.IsMatch(n.SourceCode ?? "")
                && IsFoxClass(NewParentType(file, key)) && !file.Old.KeysAt(n.Span.Start).Any();
        }

        /// <summary>
        /// Q106 (<see cref="FoxQuirk"/>): an Entities ExtraInNew of a DIMENSION field (<see cref="IsNewFoxDimension"/>); a Value diff of
        /// one whose old namesake is another line of the class (an array element line, Q107, which XsParser builds under that name);
        /// a span end diff of the entity in front of a DIMENSION field whose old end runs over the field's start.
        /// </summary>
        private static bool IsFoxDimensionField(IdeDiff d, FileContext file)
        {
            if (d.Area != IdeArea.Entities)
            {
                return false;
            }
            if (d.Rule == DiffRule.ExtraInNew)
            {
                return IsNewFoxDimension(d.Key, file);
            }
            if (d.Rule != DiffRule.Value || d.Field == null)
            {
                return false;
            }
            var n = file.New.Get(d.Key);
            var o = file.Old.Get(d.Key);
            if (n?.Span != null && o?.Span != null && n.Kind == "Field" && n.TypeName == "ARRAY" && FoxDimensionLine.IsMatch(n.SourceCode ?? "")
                && IsFoxClass(NewParentType(file, d.Key)) && o.Span.Start != n.Span.Start && !FoxDimensionLine.IsMatch(o.SourceCode ?? ""))
            {
                return true;
            }
            if (!SpanEndFields.Contains(d.Field) || o?.Span == null)
            {
                return false;
            }
            var nextKey = file.New.NextKey(d.Key);
            var next = file.New.Get(nextKey);
            return next?.Span != null && IsNewFoxDimension(nextKey, file) && o.Span.Stop >= next.Span.Start;
        }

        /// <summary>
        /// Q107 (<see cref="FoxQuirk"/>): an Entities MissingInNew of an old Field of a FoxPro class whose line has its name followed by
        /// '.' or '[' (a dotted field line or an array element line) and no new entity at its start.
        /// </summary>
        private static bool IsFoxNonDeclarationField(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.MissingInNew)
            {
                return false;
            }
            var o = file.Old.Get(d.Key);
            if (o?.Span == null || o.Kind != "Field" || string.IsNullOrEmpty(o.Name) || !IsFoxClass(OldParentType(file, d.Key)) || file.New.KeysAt(o.Span.Start).Any())
            {
                return false;
            }
            var line = facts.LineText(o.Span.StartLine) ?? "";
            return !FoxDimensionLine.IsMatch(line)
                && Regex.IsMatch(line, @"(?<![\w.])" + Regex.Escape(o.Name) + @"\s*[.\[]", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        }

        /// <summary>
        /// Q108: the new entity <paramref name="key"/> is a Field of a FoxPro class from a line that ends a method body
        /// (<see cref="IsBodyEndingFieldLine"/>: only those lines may end one), it starts inside the range of an old member of that
        /// class with a body (the old member runs over it) and no old entity starts where it starts.
        /// </summary>
        private static bool IsMethodBodyLineField(string key, FileContext file)
        {
            var n = file.New.Get(key);
            if (n?.Span == null || n.Kind != "Field" || !IsBodyEndingFieldLine(n) || !IsFoxClass(NewParentType(file, key)) || file.Old.KeysAt(n.Span.Start).Any())
            {
                return false;
            }
            return file.OldFile.Entities.Exists(o => o.Span != null && !o.SingleLine && (IsMethodKind(o.Kind) || o.Kind == "Constructor" || o.Kind == "Destructor")
                && (o.ParentPath ?? "") == (n.ParentPath ?? "") && o.Span.Start < n.Span.Start && o.Span.Stop >= n.Span.Start);
        }

        /// <summary>
        /// Q108 (<see cref="FoxQuirk"/>): an Entities ExtraInNew of such a Field (<see cref="IsMethodBodyLineField"/>), a Locals MissingInNew
        /// of an old local declared on the line of one (a FIELD line is a local of the method for XsParser), and a span end diff of an old
        /// member that runs over one.
        /// </summary>
        private static bool IsMethodBodyLineMember(IdeDiff d, FileContext file, OldFacts facts)
        {
            switch (d.Area)
            {
                case IdeArea.Entities when d.Rule == DiffRule.ExtraInNew:
                    return IsMethodBodyLineField(d.Key, file);
                case IdeArea.Locals when d.Rule == DiffRule.MissingInNew:
                {
                    var local = IdeLookup.Local(file.OldFile, d.Key);
                    return local?.Span != null && file.New.Keys.Exists(k => file.New.Get(k).Span?.StartLine == local.Span.StartLine && IsMethodBodyLineField(k, file));
                }
                case IdeArea.Entities when d.Rule == DiffRule.Value && d.Field != null && SpanEndFields.Contains(d.Field):
                {
                    var o = file.Old.Get(d.Key);
                    return o?.Span != null && file.New.Keys.Exists(k =>
                    {
                        var n = file.New.Get(k);
                        return n.Span != null && n.Span.Start > o.Span.Start && n.Span.Start <= o.Span.Stop && IsMethodBodyLineField(k, file);
                    });
                }
                default:
                    return false;
            }
        }

        // ---- locals-pass and token quirks (every dialect, behind the other quirk rules) ----

        /// <summary>
        /// Q115: the new parser reads a statement the rule set claims (<see cref="IdeCommandLine.Claimed"/>: the oracle found a
        /// #command-type rule that starts at its first token; the header ASSERT of FoxPro, DEFAULT x TO 1 of VO) as one opaque UDC statement
        /// whose first token is the rule's UDC_KEYWORD, where the old parser read the words by its own lexer's reading of the line. A
        /// difference of an entity, block or local whose line (the new element's, else the old element's) is the first line of such a
        /// statement; for a block or a local also a line inside it (a ';' continuation). Without the new side's command lines nothing is claimed.
        /// Also the children / closed diff of an enclosing block that an unclosed old block on such a line took the keywords of
        /// (<see cref="CommandBlockCause"/>, <see cref="OldCommandBlockCause"/>).
        /// </summary>
        private static bool IsClaimedUdcStatementDiff(IdeDiff d, FileContext file)
        {
            int line;
            bool firstLineOnly = d.Area == IdeArea.Entities;
            switch (d.Area)
            {
                case IdeArea.Entities:
                    line = file.New.Get(d.Key)?.Span?.StartLine ?? d.Line - 1;
                    break;
                case IdeArea.Blocks:
                    line = IdeLookup.Block(file.NewFile, d.Key)?.Token?.Line ?? d.Line - 1;
                    break;
                case IdeArea.Locals:
                    line = IdeLookup.Local(file.NewFile, d.Key)?.Span?.StartLine ?? d.Line - 1;
                    break;
                default:
                    return false;
            }
            return line >= 0 && file.IsClaimedStatementLine(line, firstLineOnly);
        }

        /// <summary>
        /// The locals-pass and token quirks (null when none applies):
        /// <list type="bullet">
        /// <item>Q98: SourceWalker.ParseLocals puts the SourceCode of every preprocessor pseudo entity in front of the member's text
        /// (SourceWalker.prg:117-126) without the <c>#if</c> around it, so a <c>#translate</c> of an excluded region applies to the locals
        /// (C667 <c>#ifndef __XSHARP__ / #translate AS &lt;type&gt; =&gt;</c>: the AS clause is gone, TypeName USUAL, the span ends at the
        /// name, the expression keeps the AS text). A Locals Value diff of typeName, expression, span.endColumn or span.stop of a local
        /// whose line holds the first match word of an old Translate pseudo entity in front of the owner that lies in an
        /// <c>#ifndef __XSHARP__</c> branch (<see cref="InsideIfndefXSharp"/>; probe: the entity pass honours the region, the AS types of
        /// the class's fields and of the function are kept).</item>
        /// <item>Q99: ParseLocals wraps the text of a member of an XPP class in <c>CLASS x</c> ... <c>ENDCLASS</c> (SourceWalker.prg:128-140),
        /// so its parse is InXppClass and a <c>VAR name := ...</c> line of the body is a class variable line (IsStartOfEntity
        /// <c>VAR WHEN InXppClass</c>, XsParser.prg:984), no local. A Locals ExtraInNew of a Var local on a VAR line whose owner is a
        /// member of an XPP class.</item>
        /// <item>Q100: XsParser's VS preprocessor marks the first match word of a <c>#command</c> of the dialect's standard header as
        /// UDC_KEYWORD (<c>ENDSEQUENCE</c>, <c>#xcommand ENDSEQUENCE [&lt;*any*&gt;] =&gt; END SEQUENCE</c> in XbasePPCmd.xh and
        /// HarbourCmd.xh), and ParseBlock files that token type; the new side keeps the keyword's own type. A Blocks Value diff of a
        /// token.type with Old UDC_KEYWORD and New a command word of the standard header (<see cref="XsIdeAdapter.IsStandardHeaderCommandWord"/>).</item>
        /// <item>Q101: on a line a <c>#translate</c> of the file matches, ParseLocals reads the expression from the preprocessed tokens,
        /// whose hidden text differs (<c>new Example(2)</c> with <c>#xtranslate new &lt;Exp&gt; ( [&lt;args,...&gt;] )</c> gives
        /// <c>new Example( 2)</c>; without the rule <c>new Example(2)</c>, probe). A Locals expression Value diff that differs in blanks
        /// only, on a line that holds the first match word of an old Translate pseudo entity of the file.</item>
        /// <item>Q111 (C833<c>#translate FOR EACH =&gt; FOREACH</c>): as Q100 for a rule of the file itself: XsParser's VS
        /// preprocessor marks a match word of the file's own <c>#translate</c> / <c>#command</c> as UDC_KEYWORD and ParseBlock files that
        /// token type (the EACH child of a FoxPro FOR EACH block); the new side keeps the token's own type. A Blocks Value diff of a
        /// token.type with Old UDC_KEYWORD and New a literal match word of such a rule on a line in front of the diff
        /// (<see cref="FileRuleMatchWords"/>), in a FoxPro file only.</item>
        /// </list>
        /// </summary>
        private static string LocalsPassQuirk(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area == IdeArea.Blocks && d.Rule == DiffRule.Value && d.Field != null && d.Field.EndsWith("token.type", StringComparison.Ordinal)
                && d.Old == "UDC_KEYWORD" && XsIdeAdapter.IsStandardHeaderCommandWord(d.New, file.NewFile.Dialect))
            {
                return Q100;
            }
            if (d.Area == IdeArea.Blocks && d.Rule == DiffRule.Value && d.Field != null && d.Field.EndsWith("token.type", StringComparison.Ordinal)
                && d.Old == "UDC_KEYWORD" && d.New != null && string.Equals(file.NewFile.Dialect, "FoxPro", StringComparison.OrdinalIgnoreCase)
                && FileRuleMatchWords(file, facts, beforeLine: d.Line).Contains(d.New, StringComparer.OrdinalIgnoreCase))
            {
                return Q111;
            }
            if (d.Area != IdeArea.Locals)
            {
                return null;
            }
            if (d.Rule == DiffRule.ExtraInNew)
            {
                var n = IdeLookup.Local(file.NewFile, d.Key);
                var ownerKey = IdeLookup.EntityKeyOf(d);
                var type = NewParentType(file, ownerKey) ?? file.Old.Get(file.Old.ParentKey(ownerKey));
                return n?.Span != null && n.LocalKind == "Var" && IsXppClass(type) && XppVarLocalLine.IsMatch(facts.LineText(n.Span.StartLine) ?? "") ? Q99 : null;
            }
            if (d.Rule != DiffRule.Value)
            {
                return null;
            }
            var local = IdeLookup.Local(file.NewFile, d.Key);
            var owner = file.Old.Get(IdeLookup.EntityKeyOf(d));
            if (local?.Span == null || owner?.Span == null)
            {
                return null;
            }
            var lineText = facts.LineText(local.Span.StartLine) ?? "";
            if ((d.Field == "typeName" || d.Field == "expression" || d.Field == "span.endColumn" || d.Field == "span.stop")
                && TranslateWords(file, facts, excluded: true, before: owner.Span.Start).Any(w => ContainsWord(lineText, w)))
            {
                return Q98;
            }
            if (d.Field == "expression" && d.Old != null && d.New != null && d.Old != d.New && Unblank(d.Old) == Unblank(d.New)
                && TranslateWords(file, facts, excluded: false, before: owner.Span.Start).Any(w => ContainsWord(lineText, w)))
            {
                return Q101;
            }
            return null;
        }

        private static readonly Regex XppVarLocalLine = new Regex(@"^\s*VAR\s+[A-Za-z_]\w*\s*:=", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>A #[x]translate or #[x]command line: its match pattern (group 1, in front of =&gt;).</summary>
        private static readonly Regex FileRuleDirective = new Regex(@"^\s*#\s*[xy]?(?:translate|command)\s+(.*?)=>", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q111: the literal words of the match patterns of the file's own #translate / #command rules (the old [X|Y]Translate and
        /// [X|Y]Command pseudo entities; match markers &lt;...&gt; and optional brackets are not words) on a line in front of the
        /// 1-based line <paramref name="beforeLine"/> (a rule applies to the lines behind it only).
        /// </summary>
        private static IEnumerable<string> FileRuleMatchWords(FileContext file, OldFacts facts, int beforeLine)
        {
            foreach (var e in file.OldFile.Entities)
            {
                if (e.Span == null || e.Span.StartLine + 1 >= beforeLine
                    || !(e.Kind is "Translate" or "XTranslate" or "YTranslate" or "Command" or "XCommand" or "YCommand"))
                {
                    continue;
                }
                var m = FileRuleDirective.Match(facts.LineText(e.Span.StartLine) ?? "");
                if (!m.Success)
                {
                    continue;
                }
                foreach (Match w in Regex.Matches(Regex.Replace(m.Groups[1].Value, "<[^>]*>", " "), @"[A-Za-z_]\w*"))
                {
                    yield return w.Value;
                }
            }
        }

        private static readonly Regex TranslateDirective = new Regex(@"^\s*#\s*x?translate\s+(\S+)", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// The first match words of the old Translate/XTranslate pseudo entities in front of <paramref name="before"/> whose line lies in
        /// an <c>#ifndef __XSHARP__</c> branch (<paramref name="excluded"/>) or not.
        /// </summary>
        private static IEnumerable<string> TranslateWords(FileContext file, OldFacts facts, bool excluded, int before)
        {
            foreach (var e in file.OldFile.Entities)
            {
                if (e.Span == null || e.Span.Start >= before || (e.Kind != "Translate" && e.Kind != "XTranslate") || InsideIfndefXSharp(facts, e.Span.StartLine) != excluded)
                {
                    continue;
                }
                var m = TranslateDirective.Match(facts.LineText(e.Span.StartLine) ?? "");
                if (m.Success)
                {
                    yield return m.Groups[1].Value;
                }
            }
        }

        private static readonly Regex IfDirectiveLine = new Regex(@"^\s*#\s*if", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex IfndefXSharpLine = new Regex(@"^\s*#\s*ifndef\s+__XSHARP__\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex ElseDirectiveLine = new Regex(@"^\s*#\s*(else|elif)\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex EndifDirectiveLine = new Regex(@"^\s*#\s*endif\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// The 0-based <paramref name="line"/> lies in the first branch of an <c>#ifndef __XSHARP__</c> region (nesting aware): code
        /// for other compilers, excluded for XsParser's entity pass and the compiler, which both define __XSHARP__ (Q98). Checked on the
        /// source text because a directive line of an excluded branch is no DisabledTextTrivia (<see cref="OldFacts.IsExcludedLine"/>
        /// only sees code lines).
        /// </summary>
        private static bool InsideIfndefXSharp(OldFacts facts, int line)
        {
            var stack = new List<bool>();     // per open region: still in its first branch of an #ifndef __XSHARP__
            for (int i = 0; i < line; i++)
            {
                var t = facts.LineText(i);
                if (t == null)
                {
                    return false;
                }
                if (EndifDirectiveLine.IsMatch(t))
                {
                    if (stack.Count > 0) stack.RemoveAt(stack.Count - 1);
                }
                else if (ElseDirectiveLine.IsMatch(t))
                {
                    if (stack.Count > 0) stack[stack.Count - 1] = false;
                }
                else if (IfDirectiveLine.IsMatch(t))
                {
                    stack.Add(IfndefXSharpLine.IsMatch(t));
                }
            }
            return stack.Contains(true);
        }

        private static bool ContainsWord(string line, string word)
            => Regex.IsMatch(line, @"(?<![\w$])" + Regex.Escape(word) + @"(?![\w$])", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        private static string Unblank(string s) => Regex.Replace(s, @"\s+", "");

        /// <summary>
        /// Q42: XsParser closes an accessor block (GET, SET, ADD, REMOVE, INIT) only with END plus the accessor's
        /// keyword and adds no child for a lone END; the adapter takes the lone END as the END child (XSharp.g4
        /// <c>END Key2=GET?</c>) and marks the block closed. A Blocks Value diff of such a block: a children[i] diff whose Old
        /// is null and New is End, or a closed diff false → true where the new block's last child is a lone End.
        /// </summary>
        private static bool IsAccessorLoneEnd(IdeDiff d, FileContext file)
        {
            if (d.Area != IdeArea.Blocks || d.Rule != DiffRule.Value || d.Field == null)
            {
                return false;
            }
            var n = IdeLookup.Block(file.NewFile, d.Key);
            if (n == null || !AccessorKeywords.Contains(n.Keyword ?? ""))
            {
                return false;
            }
            if (d.Field.StartsWith("children[", StringComparison.Ordinal))
            {
                return d.Old == null && d.New == "End";
            }
            return d.Field == "closed" && d.Old == "false" && d.New == "true" && n.Children.Count > 0 && n.Children[n.Children.Count - 1].Keyword == "End";
        }

        /// <summary>
        /// Q42, the entity form: XsParser.IsEndOfEntity ignores a lone END, so a
        /// property or event closed by END alone has no END block token in XsParser; the adapter adds it. An Entities Value
        /// <c>blockTokens[i]</c> diff without Old whose New is the END token of a Property or Event, on a line that holds only END
        /// (and a comment).
        /// </summary>
        private static bool IsMemberLoneEndToken(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value || d.Old != null || d.New == null
                || d.Field == null || !d.Field.StartsWith("blockTokens[", StringComparison.Ordinal) || !d.New.StartsWith("END@", StringComparison.Ordinal))
            {
                return false;
            }
            var n = file.New.Get(d.Key);
            if (n == null || (n.Kind != "Property" && n.Kind != "Event" && n.Kind != "Enum"))
            {
                return false;
            }
            var end = n.BlockTokens.Find(t => t.Type == "END" && "END@" + t.Start.ToString(CultureInfo.InvariantCulture) == d.New);
            return end != null && LoneEndLine.IsMatch(facts.LineText(end.Line) ?? "");
        }

        /// <summary>
        /// Q42, the ENUM form: an ENUM closed by a lone END stays open for XsParser, so its last member runs over the END
        /// line and the members of the enclosing type behind it become members of the enum. The ENUMs whose new END block token
        /// is on a lone END line and whose old entity has none, as (path, END line); then: a span end diff of such an enum or of
        /// one of its members whose old end lies on or behind that line; an Entities MissingInNew of an old entity whose
        /// ParentPath is the enum's path and that starts behind the END line; and its ExtraInNew partner, the same kind and name
        /// in the enum's parent.
        /// </summary>
        private static bool IsBehindLoneEndEnum(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Entities)
            {
                return false;
            }
            var enums = new List<(string Path, string Parent, int EndLine)>();
            foreach (var key in file.New.Keys)
            {
                var e = file.New.Get(key);
                var o = file.Old.Get(key);
                if (e?.Kind != "Enum" || o == null || o.BlockTokens.Exists(t => t.Type == "END"))
                {
                    continue;
                }
                var end = e.BlockTokens.Find(t => t.Type == "END");
                if (end != null && LoneEndLine.IsMatch(facts.LineText(end.Line) ?? ""))
                {
                    var parent = e.ParentPath ?? "";
                    enums.Add((parent.Length > 0 ? parent + "/" + e.Name : e.Name ?? "", parent, end.Line));
                }
            }
            if (enums.Count == 0)
            {
                return false;
            }
            switch (d.Rule)
            {
                case DiffRule.MissingInNew:
                {
                    var o = file.Old.Get(d.Key);
                    return o?.Span != null && enums.Exists(x => (o.ParentPath ?? "") == x.Path && o.Span.StartLine > x.EndLine);
                }
                case DiffRule.ExtraInNew:
                {
                    var n = file.New.Get(d.Key);
                    return n?.Span != null && enums.Exists(x => (n.ParentPath ?? "") == x.Parent && n.Span.StartLine > x.EndLine
                        && file.OldFile.Entities.Exists(o => o.Kind == n.Kind && o.Name == n.Name && (o.ParentPath ?? "") == x.Path));
                }
                case DiffRule.Value when d.Field != null && SpanEndFields.Contains(d.Field):
                {
                    var o = file.Old.Get(d.Key);
                    if (o?.Span == null)
                    {
                        return false;
                    }
                    var path = (o.ParentPath ?? "").Length > 0 ? o.ParentPath + "/" + o.Name : o.Name ?? "";
                    // the same enum: the member's (or the enum's own) and closed by the lone END the old end runs over
                    return enums.Exists(x => ((o.ParentPath ?? "") == x.Path || (o.Kind == "Enum" && path == x.Path)) && o.Span.EndLine >= x.EndLine);
                }
                default:
                    return false;
            }
        }

        /// <summary>
        /// Q82, the start column form: on a line of enum members separated by ';' (<c>ENUM E ; MEMBER A ; MEMBER B ; END
        /// ENUM</c>) XsParser takes a member's columns from the ';' tokens around it (as the end column of Q82). A span.startColumn or
        /// span.endColumn diff of an EnumMember whose start line holds '; MEMBER'.
        /// </summary>
        private static bool IsSemicolonEnumMemberColumn(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule != DiffRule.Value || (d.Field != "span.startColumn" && d.Field != "span.endColumn"))
            {
                return false;
            }
            var n = file.New.Get(d.Key);
            return n?.Span != null && n.Kind == "EnumMember" && SemicolonMemberLine.IsMatch(facts.LineText(n.Span.StartLine) ?? "");
        }

        private static readonly Regex SemicolonMemberLine = new Regex(@";\s*MEMBER\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        private static readonly Regex LoneEndLine = new Regex(@"^\s*END\s*(//.*)?$", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        private static readonly HashSet<string> AccessorKeywords = new HashSet<string>(StringComparer.OrdinalIgnoreCase)
        {
            "Get", "Set", "Add", "Remove", "Init",
        };

        /// <summary>
        /// Q43: XsParser.ParseVOGlobals sets Const only on the second and later declarators of GLOBAL CONST. A
        /// VOGlobal modifiers diff whose New is the Old list plus Const, and whose old start line is a GLOBAL CONST line (fix
        /// round 1: XsParser's SourceCode drops the CONST, so the source line is checked).
        /// </summary>
        private static bool IsGlobalConstFirstDeclarator(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value || d.Field != "modifiers" || IdeLookup.KindOf(d) != "VOGlobal" || d.New == null)
            {
                return false;
            }
            var oldList = SplitList(d.Old);
            var newList = SplitList(d.New);
            if (oldList.Contains("Const") || !newList.Contains("Const") || newList.Count != oldList.Count + 1 || !oldList.TrueForAll(m => newList.Contains(m)))
            {
                return false;
            }
            var e = file.Old.Get(d.Key);
            var line = e?.Span == null ? null : facts.LineText(e.Span.StartLine);
            return line != null && GlobalConstLine.IsMatch(line);
        }

        private static readonly Regex GlobalConstLine = new Regex(@"\bGLOBAL\s+CONST\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        private static List<string> SplitList(string value)
            => string.IsNullOrEmpty(value) ? new List<string>() : value.Split(new[] { ", " }, StringSplitOptions.None).ToList();

        /// <summary>
        /// Q44: XsParser.ParseVODLL reads the DLL name and one '.name' only, so the entry point or the ordinal
        /// behind it is not in its source. A VODLL sourceCode diff whose New is Old plus "." and a name or a number.
        /// </summary>
        private static bool IsVoDllEntryPoint(IdeDiff d)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value || d.Field != "sourceCode" || IdeLookup.KindOf(d) != "VODLL"
                || string.IsNullOrEmpty(d.Old) || d.New == null || d.New.Length <= d.Old.Length || !d.New.StartsWith(d.Old, StringComparison.Ordinal))
            {
                return false;
            }
            var rest = d.New.Substring(d.Old.Length);
            return rest.Length > 1 && rest[0] == '.' && rest.Skip(1).All(c => char.IsLetterOrDigit(c) || c == '_');
        }

        /// <summary>
        /// Q46: a VOSTRUCT or UNION that directly follows one inside a namespace gets no Namespace from XsParser
        /// (AddAsChild runs before the END-less predecessor is popped). A VOStruct/Union namespace diff with an empty Old,
        /// whose previous old entity outside a type is a VOStruct or Union, and whose New names an old Namespace entity that
        /// contains it. With <paramref name="anyTypeKind"/> (the rule of <see cref="ResidueQuirk"/>) also a type of
        /// another kind behind such a VOSTRUCT (unsafe.prg <c>CLASS VOBitmaps</c> behind <c>VOSTRUCT PALETTEENTRY</c>; probe: a CLASS
        /// behind an END-less VOSTRUCT inside BEGIN NAMESPACE gets no Namespace from XsParser either).
        /// </summary>
        private static bool IsVoStructNamespaceLost(IdeDiff d, FileContext file, bool anyTypeKind = false)
        {
            var kind = IdeLookup.KindOf(d);
            bool kindMatches = anyTypeKind ? EntityIndex.IsTypeKind(kind) : kind == "VOStruct" || kind == "Union";
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value || d.Field != "namespace" || !kindMatches
                || !string.IsNullOrEmpty(d.Old) || string.IsNullOrEmpty(d.New))
            {
                return false;
            }
            var e = file.Old.Get(d.Key);
            if (e?.Span == null)
            {
                return false;
            }
            var previous = file.Old.PreviousKey(d.Key);
            while (previous != null && !string.IsNullOrEmpty(file.Old.Get(previous)?.ParentPath))
            {
                previous = file.Old.PreviousKey(previous);
            }
            var previousKind = file.Old.Get(previous)?.Kind;
            if (previousKind != "VOStruct" && previousKind != "Union")
            {
                return false;
            }
            return file.Old.Keys.Exists(k =>
            {
                var ns = file.Old.Get(k);
                return ns.Kind == "Namespace" && ns.Span != null && ns.Span.Start < e.Span.Start && e.Span.Start <= ns.Span.Stop
                    && (ns.Name == d.New || d.New.EndsWith("." + ns.Name, StringComparison.Ordinal));
            });
        }

        /// <summary>
        /// Q48: XsParser.IsStartOfEntity makes a line of modifiers and a name inside a
        /// member of a type a Field (STATIC x AS T), so the member ends on its own first line; the adapter keeps the static local
        /// a statement of the member (XSharp.g4 localdecl). Three shapes: an Entities MissingInNew of an old Field whose start lies
        /// inside a new member (not a type, not a field) of the same parent; a span end or END block token diff of the entity in
        /// front of such a field; a Locals ExtraInNew of that entity (XsParser saw no body).
        /// </summary>
        private static bool IsMemberLineField(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area == IdeArea.Entities && d.Rule == DiffRule.MissingInNew)
            {
                return file.IsMemberLineField(d.Key, facts);
            }
            bool endField = d.Area == IdeArea.Entities && d.Rule == DiffRule.Value && d.Field != null
                && (SpanEndFields.Contains(d.Field) || (d.Field.StartsWith("blockTokens[", StringComparison.Ordinal) && d.Old == null));
            bool local = d.Area == IdeArea.Locals && d.Rule == DiffRule.ExtraInNew;
            return (endField || local) && file.IsMemberLineField(file.Old.NextKey(IdeLookup.EntityKeyOf(d)), facts);
        }

        /// <summary>
        /// The source line of an old Field that Q48 explains: exactly the
        /// one modifier STATIC, then the name — the static local the adapter keeps as a statement in a type member body.
        /// A PRIVATE or PUBLIC name line there is a field on both sides (the runner parses without the memvar
        /// option), so a swallowed one is not Q48; nor is a real class variable (<c>EXPORT x AS INT</c>,
        /// <c>PRIVATE STATIC x AS INT</c>) swallowed by a body.
        /// </summary>
        private static bool IsMemberLineFieldSource(string line)
        {
            if (line == null)
            {
                return false;
            }
            var m = MemberLineFieldLine.Match(line);
            return m.Success && !FieldModifierWords.Contains(m.Groups["name"].Value);
        }

        private static readonly Regex MemberLineFieldLine = new Regex(
            @"^\s*STATIC\s+(?<name>[A-Za-z_]\w*)", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        private static readonly HashSet<string> FieldModifierWords = new HashSet<string>(StringComparer.OrdinalIgnoreCase)
        {
            "STATIC", "PRIVATE", "PUBLIC", "EXPORT", "PROTECTED", "INTERNAL", "HIDDEN", "INSTANCE", "CONST", "INITONLY", "VOLATILE",
            "READONLY", "NEW", "UNSAFE", "SEALED", "ABSTRACT", "FIXED", "MEMBER", "DIM", "AS",
        };

        /// <summary>
        /// Q49: XsParser.ParseParameterList reads AS, IN, OUT, REF and PARAMS but not IS, so a parameter declared
        /// <c>name IS Type</c> gets USUAL and the loop stops without a comma: the later parameters, the return type, the
        /// calling convention and the rest of the header are lost. The old entity's last parameter k is untyped (USUAL or
        /// empty), the new parameter k has the same name and another type, and the new source has "name IS"; the diff is a
        /// typeName, sourceCode or callingConvention diff of that entity or a parameters[j] diff with j at or after k.
        /// </summary>
        private static bool IsParameterTypeIsClause(IdeDiff d, FileContext file)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value || d.Field == null)
            {
                return false;
            }
            var o = file.Old.Get(d.Key);
            var n = file.New.Get(d.Key);
            if (o?.Parameters == null || n?.Parameters == null || o.Parameters.Count == 0 || string.IsNullOrEmpty(n.SourceCode))
            {
                return false;
            }
            int k = o.Parameters.Count - 1;
            var op = o.Parameters[k];
            if (k >= n.Parameters.Count || string.IsNullOrEmpty(op.Name) || (!string.IsNullOrEmpty(op.TypeName) && op.TypeName != "USUAL")
                || !string.Equals(op.Name, n.Parameters[k].Name, StringComparison.OrdinalIgnoreCase)
                || string.Equals(op.TypeName ?? "", n.Parameters[k].TypeName ?? "", StringComparison.Ordinal)
                || !Regex.IsMatch(n.SourceCode, @"(?<![\w@])" + Regex.Escape(op.Name) + @"\s+IS\s",
                    RegexOptions.IgnoreCase | RegexOptions.CultureInvariant))
            {
                return false;
            }
            if (d.Field == "typeName" || d.Field == "sourceCode" || d.Field == "callingConvention")
            {
                return true;
            }
            return ParameterIndex(d.Field) is int j && j >= k;
        }

        /// <summary>The index i of a parameters[i] or parameters[i].* field; null for other fields.</summary>
        private static int? ParameterIndex(string field)
        {
            if (field == null || !field.StartsWith("parameters[", StringComparison.Ordinal))
            {
                return null;
            }
            int close = field.IndexOf(']');
            return close > 11 && int.TryParse(field.Substring(11, close - 11), NumberStyles.Integer, CultureInfo.InvariantCulture, out int j) ? j : (int?)null;
        }

        /// <summary>
        /// Q50: XsParser's initializer expression stops at IS, so <c>GLOBAL x := 512 IS DWORD</c> or
        /// <c>LOCAL x := SELF IS Foo</c> has the value 512 / SELF and the type DWORD / Foo, while the expression parser takes
        /// <c>512 IS DWORD</c> as a type check (as the compiler does). A value (Entities) or expression (Locals) diff whose New
        /// is Old plus " IS name"; the entity's typeName and the local's other fields follow
        /// (<see cref="AdoptTypeTextSiblingCauses"/>). The start line of the old entity or local holds
        /// Old, IS and the name.
        /// </summary>
        /// <remarks>
        /// The rule also covers the rest of the expression behind the type (<c>x IS NULL .or. …</c>), to IS NOT, and to the
        /// sourceCode of an expression-bodied member (<c>METHOD M() AS LOGIC =&gt; o IS T</c>), which XsParser ends at the IS as well.
        /// </remarks>
        private static bool IsInitializerCutAtIs(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule != DiffRule.Value || string.IsNullOrEmpty(d.Old) || d.New == null || d.New.Length <= d.Old.Length
                || !((d.Area == IdeArea.Entities && (d.Field == "value" || d.Field == "sourceCode")) || (d.Area == IdeArea.Locals && d.Field == "expression"))
                || !d.New.StartsWith(d.Old, StringComparison.Ordinal))
            {
                return false;
            }
            var m = InitializerIsRest.Match(d.New.Substring(d.Old.Length));
            if (!m.Success)
            {
                return false;
            }
            var span = d.Area == IdeArea.Entities ? file.Old.Get(d.Key)?.Span : IdeLookup.Local(file.OldFile, d.Key)?.Span;
            var line = span == null ? null : facts.LineText(span.StartLine);
            return line != null && (d.Field != "sourceCode" || line.IndexOf("=>", StringComparison.Ordinal) >= 0)
                && Regex.IsMatch(line, Regex.Escape(d.Old) + @"[ \t]+IS[ \t]+(NOT[ \t]+)?" + Regex.Escape(m.Groups["type"].Value) + @"(?![\w.:])",
                RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        }

        /// <summary>" IS [NOT] type", alone or followed by a logical operator and the rest of the condition; an arithmetic rest
        /// (<c>a IS b + 1</c>) stays out.</summary>
        private static readonly Regex InitializerIsRest = new Regex(@"\A[ \t]+IS[ \t]+(NOT[ \t]+)?(?<type>[\w.:]+)[ \t]*(\z|(\.OR\.|\.AND\.|\|\||&&))",
            RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q51: TextRange.WithEnd sets EndColumn to the end token's Column plus its text length, which for an
        /// entity whose end follows a multi-line /* */ comment is not a column of the end line (XSharp.Rdd ACE.prg,
        /// ACEStructures.prg, WinSock.prg). A span.endColumn diff whose old and new entities have the same span.stop and
        /// span.endLine, whose Old is greater than New, and (the mechanism) whose Old lies beyond the old end
        /// line including its line break: no column of that line can be reached, so only a token that started on an earlier
        /// line gives it. XsParser's ordinary EOS end (Column + length of the CRLF) is at most the line's full length.
        /// </summary>
        private static bool IsEndColumnOfMultiLineToken(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value || d.Field != "span.endColumn")
            {
                return false;
            }
            var o = file.Old.Get(d.Key)?.Span;
            var n = file.New.Get(d.Key)?.Span;
            if (o == null || n == null || o.Stop != n.Stop || o.EndLine != n.EndLine || o.EndColumn <= n.EndColumn)
            {
                return false;
            }
            var line = facts.LineText(o.EndLine);
            return line != null && o.EndColumn > line.Length;
        }

        /// <summary>
        /// The XsParser quirks of the statements (first match wins):
        /// <list type="bullet">
        /// <item>Blocks: Q14c (<see cref="IsForDeclarationBlock"/>), Q54 (<see cref="IsOneWordEnd"/>), Q74 (<see cref="IsEndTextBehindContinuation"/>), Q66, Q68 and the block
        /// consequences of Set( (<see cref="CommandBlockCause"/>).</item>
        /// <item>Locals: Q52, Q53, Q55, Q57, Q64, Q59 (<see cref="LocalStatementQuirk"/>).</item>
        /// <item>Entities: Q47 (<see cref="IsInitExitBlockToken"/>), Q62 (<see cref="IsLocalFunctionNamespace"/>), Q65
        /// (<see cref="IsDefaultValueRunOn"/>, <see cref="IsReturnTypeLostToRunOn"/>), Q67 (<see cref="IsTypeClosedByStrayEnd"/>), Q73
        /// (<see cref="IsCommandLineStructure"/>).</item>
        /// </list>
        /// </summary>
        private static string StatementQuirk(IdeDiff d, FileContext file, OldFacts facts)
        {
            switch (d.Area)
            {
                case IdeArea.Blocks:
                    if (IsForDeclarationBlock(d, file, facts)) return Q14c;
                    if (IsOneWordEnd(d, file, facts)) return Q54;
                    if (IsEndTextBehindContinuation(d, file, facts)) return Q74;
                    var commandBlock = CommandBlockCause(d, file, facts);
                    if (commandBlock != null) return commandBlock;
                    if (IsBlockAroundLocalFunction(d, file)) return Q83;
                    if (IsForDeclarationLoopShift(d, file, facts)) return Q14c;
                    if (IsEventStatementBlock(d, file, facts)) return Q90;
                    return null;
                case IdeArea.Locals:
                    return LocalStatementQuirk(d, file, facts);
                case IdeArea.Entities:
                    if (IsInitExitBlockToken(d, file)) return Q47;
                    if (IsLocalFunctionNamespace(d, file)) return Q62;
                    if (IsDefaultValueRunOn(d, file) || IsReturnTypeLostToRunOn(d, file)) return Q65;
                    if (IsTypeClosedByStrayEnd(d, file, facts)) return Q67;
                    if (IsCommandLineStructure(d, file, facts)) return Q73;
                    return null;
                default:
                    return null;
            }
        }

        /// <summary>
        /// Q14(c): XsParser opens no block for <c>FOR LOCAL</c> /
        /// <c>FOR VAR</c> / <c>FOR IMPLIED</c> (the FOR keyword is followed by a declaration keyword, so its formatting rule does not
        /// start); the adapter opens the FOR block as for a plain FOR. A Blocks ExtraInNew whose new block is a For block on a
        /// line that starts with FOR plus LOCAL, VAR or IMPLIED.
        /// </summary>
        private static bool IsForDeclarationBlock(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule != DiffRule.ExtraInNew)
            {
                return false;
            }
            var b = IdeLookup.Block(file.NewFile, d.Key);
            return b?.Token != null && string.Equals(b.Keyword, "For", StringComparison.OrdinalIgnoreCase)
                && ForDeclarationLine.IsMatch(facts.LineText(b.Token.Line) ?? "");
        }

        /// <summary>
        /// Q83: XsParser clears its block stack at every entity start and end (XsParser.prg:329, :360), a LOCAL FUNCTION /
        /// PROCEDURE included, so a block open around a local function keeps the children it had before it and loses the later
        /// ones (its END too). A Blocks Value <c>children[i]</c> or <c>closed</c> diff of a block whose new range (its token to its
        /// last child) contains the start of a new LocalFunc/LocalProc entity, while every old child lies before that start.
        /// </summary>
        private static bool IsBlockAroundLocalFunction(IdeDiff d, FileContext file)
        {
            if (d.Area != IdeArea.Blocks || d.Rule != DiffRule.Value || d.Field == null
                || !(d.Field.StartsWith("children[", StringComparison.Ordinal) || d.Field == "closed"))
            {
                return false;
            }
            var n = IdeLookup.Block(file.NewFile, d.Key);
            var o = IdeLookup.Block(file.OldFile, d.Key);
            if (n?.Token == null || o == null || n.Children.Count == 0)
            {
                return false;
            }
            int first = n.Token.Line;
            int last = n.Children.Max(c => c.Token?.Line ?? first);
            var localFunction = file.NewFile.Entities
                .Where(e => IsLocalFunctionKind(e.Kind) && e.Span != null && e.Span.StartLine > first && e.Span.StartLine < last)
                .OrderBy(e => e.Span.StartLine).FirstOrDefault();
            return localFunction != null && o.Children.TrueForAll(c => c.Token != null && c.Token.Line < localFunction.Span.StartLine);
        }

        /// <summary>
        /// Q83, the locals form: the locals pass clears its block stack at the local function as well, so the CATCH of a TRY around
        /// it is no middle keyword (ParseBlockMiddle) and declares no local. An ExtraInNew local on a CATCH line that declares it,
        /// where the new TRY block with that Catch child holds the start of a new LocalFunc/LocalProc before the CATCH line.
        /// </summary>
        private static bool IsCatchLocalBehindLocalFunction(FileContext file, IdeLocal local, string line)
        {
            if (string.IsNullOrEmpty(local.Name) || !CatchNameLine(local.Name).IsMatch(line))
            {
                return false;
            }
            int catchLine = local.Span.StartLine;
            var tryBlock = file.NewFile.Blocks.Find(b => b.Token != null && b.Children.Exists(c => c.Token != null && c.Token.Line == catchLine
                && string.Equals(c.Keyword, "Catch", StringComparison.OrdinalIgnoreCase)));
            return tryBlock != null && file.NewFile.Entities.Exists(e => IsLocalFunctionKind(e.Kind) && e.Span != null
                && e.Span.StartLine > tryBlock.Token.Line && e.Span.StartLine < catchLine);
        }

        /// <summary>
        /// Q14c, the loop form: XsParser opens no block for FOR LOCAL / VAR / IMPLIED, so a LOOP or EXIT inside it is a
        /// jump child of the enclosing loop block (ParseBlock, the first block on the stack that can jump). A Blocks Value
        /// <c>children[...]</c> diff of a block whose old children, without the jump children that lie inside a new For block on a
        /// FOR LOCAL / VAR / IMPLIED line (and that the new block does not have), are the new children (keyword and line).
        /// </summary>
        private static bool IsForDeclarationLoopShift(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Blocks || d.Rule != DiffRule.Value || d.Field == null || !d.Field.StartsWith("children[", StringComparison.Ordinal))
            {
                return false;
            }
            var n = IdeLookup.Block(file.NewFile, d.Key);
            var o = IdeLookup.Block(file.OldFile, d.Key);
            if (n == null || o == null)
            {
                return false;
            }
            var forDeclarations = file.NewFile.Blocks.Where(b => b.Token != null && b.Children.Count > 0
                && string.Equals(b.Keyword, "For", StringComparison.OrdinalIgnoreCase) && ForDeclarationLine.IsMatch(facts.LineText(b.Token.Line) ?? "")).ToList();
            bool Lost(IdeBlockChild c) => c.Token != null && (c.Keyword == "Loop" || c.Keyword == "Exit")
                && !n.Children.Exists(x => x.Token != null && x.Token.Line == c.Token.Line)
                && forDeclarations.Exists(f => f.Token.Line < c.Token.Line && c.Token.Line <= f.Children.Max(x => x.Token?.Line ?? 0));
            var kept = o.Children.Where(c => !Lost(c)).ToList();
            return kept.Count < o.Children.Count && kept.Count == n.Children.Count
                && kept.Zip(n.Children, (a, b) => a.Keyword == b.Keyword && a.Token?.Line == b.Token?.Line).All(x => x);
        }

        /// <summary>
        /// Q90, the EVENT form: a statement line starting with <c>event:</c> or <c>event.</c> (a parameter or local named
        /// event) starts with the EVENT keyword for XsParser's VS lexer, so its blocks pass opens an Event block there and the
        /// block around it loses its later children. A Blocks MissingInNew of an old Event block on such a line; a Blocks Value
        /// <c>children[i]</c> or <c>closed</c> diff of a block whose new range holds such a block's line while every old child lies
        /// before it.
        /// </summary>
        private static bool IsEventStatementBlock(IdeDiff d, FileContext file, OldFacts facts)
        {
            bool EventStatement(IdeBlock b) => b?.Token != null && string.Equals(b.Keyword, "Event", StringComparison.OrdinalIgnoreCase)
                && EventStatementLine.IsMatch(facts.LineText(b.Token.Line) ?? "");
            if (d.Area != IdeArea.Blocks)
            {
                return false;
            }
            if (d.Rule == DiffRule.MissingInNew)
            {
                return EventStatement(IdeLookup.Block(file.OldFile, d.Key));
            }
            if (d.Rule != DiffRule.Value || d.Field == null || !(d.Field.StartsWith("children[", StringComparison.Ordinal) || d.Field == "closed"))
            {
                return false;
            }
            var n = IdeLookup.Block(file.NewFile, d.Key);
            var o = IdeLookup.Block(file.OldFile, d.Key);
            if (n?.Token == null || o == null || n.Children.Count == 0)
            {
                return false;
            }
            int last = n.Children.Max(c => c.Token?.Line ?? n.Token.Line);
            var events = file.OldFile.Blocks.Where(b => EventStatement(b) && b.Token.Line > n.Token.Line && b.Token.Line < last).ToList();
            return events.Count > 0 && o.Children.TrueForAll(c => c.Token != null && c.Token.Line < events.Min(b => b.Token.Line));
        }

        private static readonly Regex EventStatementLine = new Regex(@"^\s*EVENT\s*[:.]", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q90, the modifier form: a member named with a modifier keyword (<c>abstract := 2</c>) starts with a modifier
        /// for XsParser, so it is no member, and in an ENUM the members behind it are lost too. An Entities ExtraInNew of a
        /// member so named, or of an EnumMember behind one (same parent, the earlier one ExtraInNew too); a span end diff of the
        /// entity in front of such a member whose old end lies at or behind that member's start.
        /// </summary>
        private static bool IsModifierNamedMember(IdeDiff d, FileContext file, OldFacts facts)
        {
            // the new members named with a modifier that the old side does not have, declared so on an active line (the word in the
            // name position: followed by := or AS)
            var lost = file.New.Keys.Where(k => file.Old.Get(k) == null).Select(file.New.Get)
                .Where(e => e?.Span != null && ModifierNames.Contains(e.Name ?? "") && !facts.IsExcludedLine(e.Span.StartLine)
                    && Regex.IsMatch(facts.LineText(e.Span.StartLine) ?? "", @"\b" + Regex.Escape(e.Name) + @"\s*(:=|AS\b)",
                        RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)).ToList();
            if (lost.Count == 0)
            {
                return false;
            }
            if (d.Rule == DiffRule.ExtraInNew)
            {
                var n = file.New.Get(d.Key);
                if (n == null)
                {
                    return false;
                }
                if (lost.Contains(n))
                {
                    return true;
                }
                return n.Kind == "EnumMember" && n.Span != null && lost.Exists(e => e.Kind == "EnumMember" && e.ParentPath == n.ParentPath && e.Span.Start < n.Span.Start);
            }
            if (d.Rule != DiffRule.Value || d.Field == null || !SpanEndFields.Contains(d.Field))
            {
                return false;
            }
            var mine = file.New.Get(d.Key);
            var old = file.Old.Get(d.Key);
            if (mine?.Span == null || old?.Span == null)
            {
                return false;
            }
            var next = file.NewFile.Entities.Where(e => e.Span != null && e.ParentPath == mine.ParentPath && e.Span.Start > mine.Span.Stop)
                .OrderBy(e => e.Span.Start).FirstOrDefault();
            return next != null && lost.Contains(next) && old.Span.Stop >= next.Span.Start;
        }

        private static readonly HashSet<string> ModifierNames = new HashSet<string>(StringComparer.OrdinalIgnoreCase)
        {
            "abstract", "virtual", "sealed", "override",
        };

        private static readonly Regex ForDeclarationLine = new Regex(@"^\s*FOR\s+(LOCAL|VAR|IMPLIED)\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q54: XsParser's VS lexer reads ENDFOR, ENDSEQUENCE and ENDTRY as end keywords in every dialect, while
        /// the compiler's lexer (and the new parser) knows them only in FoxPro / XBase++; in Core and VO they are identifiers and the
        /// block stays open. A Blocks Value diff of a block whose old last child is such a one-word end (on a line that starts with
        /// it): that child missing on the new side, or closed true → false.
        /// </summary>
        private static bool IsOneWordEnd(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule != DiffRule.Value || d.Field == null)
            {
                return false;
            }
            var o = IdeLookup.Block(file.OldFile, d.Key);
            if (o == null || o.Children.Count == 0)
            {
                return false;
            }
            var last = o.Children[o.Children.Count - 1];
            if (last.Token == null || !OneWordEnds.Contains(last.Keyword ?? "") || !OneWordEndLine.IsMatch(facts.LineText(last.Token.Line) ?? ""))
            {
                return false;
            }
            if (d.Field.StartsWith("children[", StringComparison.Ordinal))
            {
                return d.New == null && OneWordEnds.Contains(d.Old ?? "");
            }
            return d.Field == "closed" && d.Old == "true" && d.New == "false";
        }

        private static readonly HashSet<string> OneWordEnds = new HashSet<string>(StringComparer.OrdinalIgnoreCase)
        {
            "EndFor", "Endsequence", "EndTry",
        };

        /// <summary>
        /// Q74: XsParser does not see an ENDTEXT that follows a line continuation (<c>other text;</c> and ENDTEXT on the next line, C947), so its
        /// PP_text block of the TEXT command stays open; the compiler's text mode (and the adapter) end the text there. A Blocks Value
        /// diff of a PP_text block: its PP_endtext child missing on the old side (children[i], Old none), or closed false → true, where
        /// the line in front of the new PP_endtext ends with ';'.
        /// </summary>
        private static bool IsEndTextBehindContinuation(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule != DiffRule.Value || d.Field == null
                || !((d.Field.StartsWith("children[", StringComparison.Ordinal) && d.Old == null && d.New == "PP_endtext") || (d.Field == "closed" && d.Old == "false" && d.New == "true")))
            {
                return false;
            }
            var n = IdeLookup.Block(file.NewFile, d.Key);
            if (n == null || n.Keyword != "PP_text" || n.Children.Count != 1 || n.Children[0].Token == null || n.Children[0].Token.Line == 0)
            {
                return false;
            }
            return (facts.LineText(n.Children[0].Token.Line - 1) ?? "").TrimEnd().EndsWith(";", StringComparison.Ordinal);
        }

        private static readonly Regex OneWordEndLine =new Regex(@"^\s*END(FOR|SEQUENCE|TRY)\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q66: XsParser.ParseBlock starts a block for a
        /// command line whose first keyword (after ParseUdcTokens) starts a formatting rule: <c>SET DEFAULT TO x</c> or
        /// <c>SET DEVICE TO …</c> a SET accessor block, <c>locate for …</c> a FOR block (UDC_KEYWORD token). The block never
        /// closes (or takes the NEXT of an enclosing FOR), so the middle and END keywords of the enclosing block no longer match
        /// the current block and are lost. Two shapes: the Blocks MissingInNew of such an old command block; a Blocks Value diff
        /// of a block B (a child the old side lacks, or closed false → true) when an old command block starts in front of the
        /// keyword that was lost: between B's token and B's new child of that index (children[i], Old none), or B's last new child
        /// (closed false → true, the END line). An old command block has no new block at its start and is a UDC_KEYWORD block (in a
        /// FoxPro file not a closed Scan block: the adapter builds the Scan block of SCAN ... ENDSCAN) or
        /// an unclosed Set block on a <c>SET name</c> line (XsParser's PP_text block of TEXT ... ENDTEXT is no command block: the adapter
        /// builds it too; its continuation case is Q74). The same consequence of an unclosed <c>SET(</c> call block (the Set( quirk,
        /// whose own Blocks diff the Set( rule takes) gets the cause Set(, and of an unclosed Global block on a
        /// <c>GLOBAL::</c> statement line (and that block's own MissingInNew) the cause Q68.
        /// A command block behind the lost keyword cannot explain it (a TRY whose
        /// FINALLY comes before the command line loses only its END TRY), so the range ends at the new child of the diff's index.
        /// </summary>
        private static string CommandBlockCause(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule == DiffRule.MissingInNew)
            {
                return OldCommandBlockCause(IdeLookup.Block(file.OldFile, d.Key), file, facts);
            }
            if (!LostChildRange(d, file, out int from, out int to))
            {
                return null;
            }
            string cause = null;
            foreach (var u in file.OldFile.Blocks)
            {
                if (u.Token != null && u.Token.Start > from && u.Token.Start < to)
                {
                    var c = OldCommandBlockCause(u, file, facts);
                    if (c == Q66)
                    {
                        return Q66;
                    }
                    cause ??= c;
                }
            }
            return cause;
        }

        /// <summary>
        /// The range of a Blocks Value diff of a block B whose keyword the old side lost (<see cref="CommandBlockCause"/>): from B's
        /// token to B's new child of the diff's index (children[i] with an Old none) or to B's last new child (closed false → true, the
        /// END line). False for any other diff.
        /// </summary>
        private static bool LostChildRange(IdeDiff d, FileContext file, out int from, out int to)
        {
            from = to = 0;
            if (d.Rule != DiffRule.Value || d.Field == null)
            {
                return false;
            }
            var n = IdeLookup.Block(file.NewFile, d.Key);
            if (n?.Token == null || n.Children.Count == 0)
            {
                return false;
            }
            int child;
            if (d.Field.StartsWith("children[", StringComparison.Ordinal) && d.Old == null)
            {
                // the lost child: the new child of that index (children[i] with an Old none is one the old side lacks)
                if (!int.TryParse(d.Field.Substring("children[".Length).TrimEnd(']'), NumberStyles.None, CultureInfo.InvariantCulture, out child) || child >= n.Children.Count)
                {
                    return false;
                }
            }
            else if (d.Field == "closed" && d.Old == "false" && d.New == "true")
            {
                child = n.Children.Count - 1;       // the END line
            }
            else
            {
                return false;
            }
            if (n.Children[child].Token == null)
            {
                return false;
            }
            from = n.Token.Start;
            to = n.Children[child].Token.Start;
            return true;
        }

        /// <summary>
        /// Q66 for an old command block, Set( for an unclosed old SET( call block, Q68 (R925) for an unclosed old Global
        /// block on a <c>GLOBAL::</c> statement line (XsParser.ParseBlock takes the GLOBAL of the alias for the GLOBAL entity's
        /// formatting rule), null otherwise (see <see cref="CommandBlockCause"/>).
        /// </summary>
        private static string OldCommandBlockCause(IdeBlock u, FileContext file, OldFacts facts)
        {
            if (u?.Token == null || file.NewFile.Blocks.Exists(b => b.Token != null && b.Token.Start == u.Token.Start))
            {
                return null;
            }
            var cause = OldCommandBlockCauseCore(u, file, facts);
            if (cause == null && !u.Closed && file.IsClaimedStatementLine(u.Token.Line, false))
            {
                // an unclosed old block that is no command block of the rules above, on a line the new parser reads as a
                // claimed UDC statement (Q115): FoxPro's `DELETE ALL FOR <cond> IN <alias>`, whose FOR XsParser takes for a FOR block
                // that never closes, loses the middle and END keywords of the enclosing block as a command block does; the block's
                // own MissingInNew is Q115 by the later rule anyway
                cause = Q115;
            }
            return cause;
        }

        private static string OldCommandBlockCauseCore(IdeBlock u, FileContext file, OldFacts facts)
        {
            if (u.Token.Type == "UDC_KEYWORD")
            {
                // in a FoxPro file a closed Scan block (SCAN ... ENDSCAN / END SCAN, closed by its own end line, which
                // the adapter builds too) is no Q66; a closed command block that took the NEXT of an enclosing FOR (`locate for`, R915)
                // still is. FoxPro only, so the causes outside the FoxPro files do not change
                return u.Closed && string.Equals(u.Keyword, "Scan", StringComparison.OrdinalIgnoreCase)
                    && string.Equals(file.NewFile.Dialect, "FoxPro", StringComparison.OrdinalIgnoreCase) ? null : Q66;
            }
            if (!u.Closed && string.Equals(u.Keyword, "Global", StringComparison.OrdinalIgnoreCase))
            {
                return GlobalAliasLine.IsMatch(facts.LineText(u.Token.Line) ?? "") ? Q68 : null;
            }
            if (u.Closed || !string.Equals(u.Keyword, "Set", StringComparison.OrdinalIgnoreCase))
            {
                return null;
            }
            var line = facts.LineText(u.Token.Line) ?? "";
            return SetCommandLine.IsMatch(line) ? Q66 : SetCallLine.IsMatch(line) ? SetCall : null;
        }

        private static readonly Regex GlobalAliasLine = new Regex(@"^\s*GLOBAL\s*::", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex SetCommandLine = new Regex(@"^\s*SET\s+[A-Za-z_]", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex SetCallLine = new Regex(@"^\s*SET\s*\(", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// The Locals quirks of the statements:
        /// <list type="bullet">
        /// <item>Q52: XsParser.ParseBlockMiddle takes the token after CATCH for the name, so <c>CATCH TO x</c> declares a
        /// local named TO: a MissingInNew local TO on a CATCH TO line, and the ExtraInNew local the adapter declares on such a
        /// line where the old owner has a local TO.</item>
        /// <item>Q53: XsParser's locals pass runs ParseBlock only on the lines its main loop reaches;
        /// a line behind one that was already read to its EOS (ELSE via ReadLine, ELSEIF/CASE via ParseForInlineLocals, FOREACH, a line with OUT or IS
        /// designations) skips it, so the locals pass's block stack diverges and a CATCH is no middle keyword of the current
        /// block: no local. An ExtraInNew local on a CATCH line that declares it (<c>CATCH [TO] name</c>, the name is checked)
        /// where the old owner has no local on that line, while the old blocks (the blocks pass) have a Catch child on that line.</item>
        /// <item>Q55: no locals for BEGIN USING / BEGIN FIXED declarations: an ExtraInNew local on such a line.</item>
        /// <item>Q57: no local for <c>IS NOT T VAR x</c>: an ExtraInNew local x on a line with that pattern.</item>
        /// <item>Q71: XsParser.ParseStatement reads a statement line that holds an OUT token
        /// anywhere only for inline OUT locals (ParseForInlineLocals, XsParser.prg:3013), so <c>VAR x := F(a, OUT VAR y)</c> declares y
        /// but not x: an ExtraInNew local on a LOCAL/VAR line with an OUT word where the old owner has no local of that name on the
        /// line.</item>
        /// <item>Q64: the AS type behind a block lambda's closing brace is lost: a typeName diff of a local whose old
        /// type is the dialect's missing type XsParser falls back to (<see cref="XsParserConventions.MissingLocalType"/>: OBJECT in
        /// Core, USUAL otherwise) and whose old start line opens a block lambda (<c>{ =&gt;</c> or <c>{|a| =&gt;</c>
        /// at its end).</item>
        /// <item>Q59: the member also gets the locals of its local functions: a Locals MissingInNew or Value diff of an
        /// owner that is not a local function, whose old locals of the same name up to the key's occurrence include one inside a
        /// new LOCAL FUNCTION/PROCEDURE of the owner (the missing locals themselves and the occurrence shift they cause).</item>
        /// </list>
        /// </summary>
        private static string LocalStatementQuirk(IdeDiff d, FileContext file, OldFacts facts)
        {
            var name = LocalNameOf(d.Key);
            // Q84: SourceWalker.ParseLocals lexes the member's text alone (SourceWalker.prg:106-146), so an #else or
            // #endif inside it whose #if lies before the member flips the branch, and XsParser takes locals from code the file's
            // preprocessor excludes: a MissingInNew local whose old start line is excluded
            if (d.Rule == DiffRule.MissingInNew)
            {
                // the old local's line less the owner's Q17 prefix shift is its line in the file
                var excluded = IdeLookup.Local(file.OldFile, d.Key);
                if (excluded?.Span != null && facts.IsExcludedLine(excluded.Span.StartLine - facts.PrefixLineShift(IdeLookup.EntityKeyOf(d))))
                {
                    return Q84;
                }
            }
            // Q84, the type form: an accessor's implicit Value local takes its type from the member's declaration, and with
            // the declaration in an #ifndef / #else XsParser reads the excluded one: a typeName diff of the Value local of a
            // property, event, ACCESS or ASSIGN whose Old is the type of an excluded line of the old owner's range
            if (d.Rule == DiffRule.Value && d.Field == "typeName" && !string.IsNullOrEmpty(d.Old)
                && string.Equals(name, "Value", StringComparison.OrdinalIgnoreCase))
            {
                var owner = file.Old.Get(IdeLookup.EntityKeyOf(d));
                if (owner?.Span != null && (owner.Kind == "Property" || owner.Kind == "Event" || owner.Kind == "Access" || owner.Kind == "Assign"))
                {
                    var asOld = new Regex(@"\bAS\s+" + Regex.Escape(d.Old) + @"(?![\w.])", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
                    for (int i = owner.Span.StartLine; i <= owner.Span.EndLine; i++)
                    {
                        if (facts.IsExcludedLine(i) && asOld.IsMatch(facts.LineText(i) ?? ""))
                        {
                            return Q84;
                        }
                    }
                }
            }
            if (d.Rule == DiffRule.MissingInNew && string.Equals(name, "TO", StringComparison.OrdinalIgnoreCase))
            {
                var o = IdeLookup.Local(file.OldFile, d.Key);
                if (o?.Span != null && CatchToLine.IsMatch(facts.LineText(o.Span.StartLine) ?? ""))
                {
                    return Q52;
                }
            }
            if (d.Rule == DiffRule.ExtraInNew)
            {
                var n = IdeLookup.Local(file.NewFile, d.Key);
                var line = n?.Span == null ? null : facts.LineText(n.Span.StartLine);
                // no quirk explains a new local in excluded code (since S1 these rules run in front of if-region)
                if (line != null && !facts.IsExcludedLine(n.Span.StartLine))
                {
                    int lineNumber = n.Span.StartLine;
                    if (CatchToLine.IsMatch(line) && OldOwnerHasLocalOnLine(d, file, lineNumber, "TO")) return Q52;
                    if (!string.IsNullOrEmpty(n.Name) && CatchNameLine(n.Name).IsMatch(line) && !OldOwnerHasLocalOnLine(d, file, lineNumber, null)
                        && file.OldFile.Blocks.Exists(b => b.Children.Exists(c => c.Token != null && c.Token.Line == lineNumber && string.Equals(c.Keyword, "Catch", StringComparison.OrdinalIgnoreCase))))
                    {
                        return Q53;
                    }
                    if (StaticLocalLine.IsMatch(line) && IsBehindMiddleKeywordLine(facts, lineNumber) && !OldOwnerHasLocalOnLine(d, file, lineNumber, null)) return Q53;
                    if (IsDeconstructionLocal(n.Name, line)) return Q89;
                    if (ForeachFieldLine.IsMatch(line) && string.Equals(n.Name, "field", StringComparison.OrdinalIgnoreCase)) return Q90;
                    if (!OldOwnerHasLocalOnLine(d, file, lineNumber, null) && IsCatchLocalBehindLocalFunction(file, n, line)) return Q83;
                    if (BeginUsingLine.IsMatch(line)) return Q55;
                    if (DeclarationLine.IsMatch(line) && !OldOwnerHasLocalOnLine(d, file, lineNumber, n.Name))
                    {
                        // the OUT on a continued line of the statement; and the other half of the split, a VAR / LOCAL line
                        // without OUT is read by ParseDeclarationStatement only, so an IS T VAR x in its initializer declares nothing
                        var statement = ContinuedForwardText(facts, lineNumber);
                        if (OutWord.IsMatch(statement)) return Q71;
                        if (!string.IsNullOrEmpty(n.Name) && Regex.IsMatch(statement, @"\bIS\s+(?!NOT\b)[^\s]+\s+VAR\s+" + Regex.Escape(n.Name) + @"\b",
                            RegexOptions.IgnoreCase | RegexOptions.CultureInvariant)) return Q71;
                    }
                    if (IsLastFunctionHeaderRange(IdeLookup.EntityKeyOf(d), file, facts)) return Q91;
                    if (!string.IsNullOrEmpty(n.Name) && Regex.IsMatch(line, @"\bIS\s+NOT\s+[^\s]+\s+VAR\s+" + Regex.Escape(n.Name) + @"\b",
                        RegexOptions.IgnoreCase | RegexOptions.CultureInvariant))
                    {
                        return Q57;
                    }
                }
            }
            if (d.Rule == DiffRule.Value && d.Field == "typeName" && !string.IsNullOrEmpty(d.New)
                && string.Equals(d.Old, XsParserConventions.MissingLocalType(file.NewFile.Dialect ?? file.OldFile.Dialect), StringComparison.OrdinalIgnoreCase))
            {
                // the new local's line, since the old one is late by the owner's Q17 prefix shift
                var o = IdeLookup.Local(file.NewFile, d.Key) ?? IdeLookup.Local(file.OldFile, d.Key);
                if (o?.Span != null && BlockLambdaOpenLine.IsMatch(facts.LineText(o.Span.StartLine) ?? ""))
                {
                    return Q64;
                }
            }
            return IsLocalFunctionLocalOfOwner(d, file, name) ? Q59 : null;
        }

        /// <summary>
        /// unnamed-local, the declarators beside it: where XsParser makes a local without a name on a LOCAL line, it reads
        /// no further declarator of the statement and copies no type forward (ParseDeclarationStatement, XsParser.prg:3194-3210), so
        /// the declarators in front keep the dialect's missing type and the ones behind are lost. A typeName diff whose Old is the
        /// missing type, or an ExtraInNew, of a local on a line where the old owner has a local without a name.
        /// </summary>
        private static bool IsBesideUnnamedLocal(IdeDiff d, FileContext file)
        {
            IdeLocal local;
            if (d.Rule == DiffRule.ExtraInNew)
            {
                local = IdeLookup.Local(file.NewFile, d.Key);
            }
            else if (d.Rule == DiffRule.Value && d.Field == "typeName"
                && string.Equals(d.Old, XsParserConventions.MissingLocalType(file.NewFile.Dialect ?? file.OldFile.Dialect), StringComparison.OrdinalIgnoreCase))
            {
                // a declarator without an initializer: the type a Q16 cut initializer loses is Q16's (the sibling rule gives it)
                local = IdeLookup.Local(file.OldFile, d.Key);
                if (!string.IsNullOrEmpty(local?.Expression))
                {
                    return false;
                }
            }
            else
            {
                return false;
            }
            var owner = IdeLookup.EntityKeyOf(d);
            return local?.Span != null && owner != null && file.OldFile.LocalsByEntity.TryGetValue(owner, out var olds)
                && olds.Exists(l => string.IsNullOrEmpty(l.Name) && l.Span != null && l.Span.StartLine == local.Span.StartLine);
        }

        private static readonly Regex CatchToLine = new Regex(@"^\s*CATCH\s+TO\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex MemberHeaderLine = new Regex(@"\b(FUNCTION|PROCEDURE|METHOD)\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>The text of the 0-based <paramref name="line"/> and of the lines its ';' continues into (Q71).</summary>
        private static string ContinuedForwardText(OldFacts facts, int line)
        {
            var sb = new System.Text.StringBuilder();
            for (int i = line; ; i++)
            {
                var text = facts.LineText(i);
                if (text == null)
                {
                    break;
                }
                sb.Append(text);
                int comment = text.IndexOf("//", StringComparison.Ordinal);
                if (!(comment >= 0 ? text.Substring(0, comment) : text).TrimEnd().EndsWith(";", StringComparison.Ordinal))
                {
                    break;
                }
            }
            return sb.ToString();
        }

        /// <summary>
        /// Q91: XsParser sets an entity's range end when the next entity starts or, for the last entity of its list, at
        /// the end of the file (Q3/Q12). When the last top-level FUNCTION / PROCEDURE / METHOD of a file holds a LOCAL FUNCTION /
        /// PROCEDURE, the local function is the last entity of that list, so the outer member keeps its header range, and its
        /// locals pass, which reads the member's range, finds no locals. True for the key of such a member: its old range ends on
        /// its header line (the range may start at an attribute line in front of it), and every old entity behind it is a
        /// LocalFunc / LocalProc inside its new range.
        /// </summary>
        private static bool IsLastFunctionHeaderRange(string key, FileContext file, OldFacts facts)
        {
            var o = key == null ? null : file.Old.Get(key);
            var n = key == null ? null : file.New.Get(key);
            if (o?.Span == null || n?.Span == null || n.Span.EndLine <= o.Span.EndLine
                || !(o.Kind == "Function" || o.Kind == "Procedure" || o.Kind == "Method")
                || !MemberHeaderLine.IsMatch(facts.LineText(o.Span.EndLine) ?? ""))
            {
                return false;
            }
            int index = file.OldFile.Entities.IndexOf(o);
            var behind = file.OldFile.Entities.Skip(index + 1).ToList();
            return behind.Count > 0 && behind.TrueForAll(e => IsLocalFunctionKind(e.Kind) && e.Span != null
                && e.Span.Start > n.Span.Start && e.Span.Start <= n.Span.Stop);
        }

        /// <summary>
        /// Q89: ParseDeclarationStatement reads VAR / LOCAL plus a name (ParseImpliedVar, ParseLocalVar), so a deconstruction
        /// <c>VAR (a, b) := …</c> declares no local. The local is named inside the parentheses of such a line.
        /// </summary>
        private static bool IsDeconstructionLocal(string name, string line)
        {
            var m = DeconstructionLine.Match(line);
            return m.Success && !string.IsNullOrEmpty(name)
                && m.Groups[1].Value.Split(',').Any(p => string.Equals(p.Trim(), name, StringComparison.OrdinalIgnoreCase));
        }

        private static readonly Regex DeconstructionLine = new Regex(@"^\s*(?:VAR|LOCAL)\s*\(([^()]*)\)\s*:=", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        /// <summary>Q90: FOREACH field AS …: the VS lexer reads FIELD as the keyword, so ParseForLocalDeclaration finds no identifier.</summary>
        private static readonly Regex ForeachFieldLine = new Regex(@"^\s*FOREACH\s+FIELD\s+(AS|IN)\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex StaticLocalLine = new Regex(@"^\s*STATIC\s+LOCAL\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex MiddleKeywordLine = new Regex(@"^\s*(ELSE|ELSEIF|CASE|OTHERWISE|FINALLY|RECOVER)\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex CommentOrBlankLine = new Regex(@"^\s*(//.*)?$", RegexOptions.CultureInvariant);

        /// <summary>
        /// Q53, the mechanism: the code line in front of the 0-based <paramref name="line"/> starts with a middle keyword
        /// that XsParser.ParseBlockMiddle reads to its end (ELSE, FINALLY, RECOVER, OTHERWISE via ReadLine, XsParser.prg:1151 and
        /// XSharpTokenList.prg:166; ELSEIF, CASE via ParseForInlineLocals and ReadUntilEos, XsParser.prg:1143-1145 and :3034), so
        /// the main loop's ParseStatement (XsParser.prg:366-367) reads <paramref name="line"/> without ParseBlock and without the
        /// modifiers: no block keyword and no STATIC there (ParseStatement OTHERWISE, XsParser.prg:3103). Blank and comment lines
        /// in between hold no tokens.
        /// </summary>
        private static bool IsBehindMiddleKeywordLine(OldFacts facts, int line)
        {
            for (int i = line - 1; i >= 0; i--)
            {
                var text = (facts.LineText(i) ?? "").TrimEnd('\r', '\n');
                if (!CommentOrBlankLine.IsMatch(text))
                {
                    return MiddleKeywordLine.IsMatch(text);
                }
            }
            return false;
        }

        /// <summary>A CATCH line that declares <paramref name="name"/>: CATCH [TO] name (the Q53 CATCH identifier check).</summary>
        private static Regex CatchNameLine(string name)
            => new Regex(@"^\s*CATCH\s+(TO\s+)?" + Regex.Escape(name) + @"(?![\w])", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex DeclarationLine = new Regex(@"^\s*(LOCAL|VAR)\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex OutWord = new Regex(@"(?<![\w.:])OUT\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        private static readonly Regex BeginUsingLine = new Regex(@"^\s*BEGIN\s+(USING|FIXED)\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        /// <summary>A block lambda's opening line; also an anonymous method's (<c>DELEGATE (a AS T) {</c>).</summary>
        private static readonly Regex BlockLambdaOpenLine = new Regex(@"(\{\s*(\|[^|]*\|\s*)?=>|\bDELEGATE\s*\([^)]*\)\s*\{)\s*(//.*)?$", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// S2: locals are keyed by owner, name and occurrence, so a local that a quirk drops from
        /// (or adds to) one side pairs every later local of that name with the wrong partner: span diffs and a trailing
        /// ExtraInNew/MissingInNew that no rule explains, since that local's line has a partner on the other side. The owner's old
        /// and new locals of the diff's name are aligned by start line (old lines less the owner's Q17 prefix shift); when the
        /// one-sided locals are all on one side, each of them gets the same <c>xsparser:*</c> cause as a lone ExtraInNew /
        /// MissingInNew (<see cref="CauseOf"/> without this rule), and the diff's occurrence pairs two different locals or none,
        /// the diff gets that cause. Otherwise null (no root, roots of different causes or none, a local on both sides).
        /// </summary>
        private static string OccurrenceShiftQuirk(IdeDiff d, FileContext file, OldFacts facts)
        {
            var name = LocalNameOf(d.Key);
            var owner = IdeLookup.EntityKeyOf(d);
            if (name == null || owner == null || !(LocalOccurrenceOf(d.Key) is int k))
            {
                return null;
            }
            var olds = LocalsNamed(file.OldFile, owner, name);
            var news = LocalsNamed(file.NewFile, owner, name);
            int shift = facts.PrefixLineShift(owner);
            var oldOnly = OneSided(olds, news.Select(l => l.Span.StartLine), shift);
            var newOnly = OneSided(news, olds.Select(l => l.Span.StartLine - shift), 0);
            if ((oldOnly.Count == 0) == (newOnly.Count == 0))
            {
                return null;
            }
            // the locals on both sides, paired in order, must agree; a pair with other values is a
            // difference of its own, which the shift must not hide
            var oldPaired = olds.Where((l, i) => !oldOnly.Contains(i)).ToList();
            var newPaired = news.Where((l, i) => !newOnly.Contains(i)).ToList();
            for (int i = 0; i < oldPaired.Count && i < newPaired.Count; i++)
            {
                var o = oldPaired[i];
                var n = newPaired[i];
                if (o.TypeName != n.TypeName || o.LocalKind != n.LocalKind || o.IsArray != n.IsArray || o.Expression != n.Expression)
                {
                    return null;
                }
            }
            bool newSide = newOnly.Count > 0;
            // the diff's occurrence must pair two different locals, or one with none on the side the roots leave short (dropped
            // locals end in an ExtraInNew, added ones in a MissingInNew)
            bool consistent = d.Rule == DiffRule.Value ? k < olds.Count && k < news.Count && olds[k].Span.StartLine - shift != news[k].Span.StartLine
                : d.Rule == DiffRule.ExtraInNew ? newSide && k < news.Count && k >= olds.Count
                : d.Rule == DiffRule.MissingInNew && !newSide && k < olds.Count && k >= news.Count;
            if (!consistent)
            {
                return null;
            }
            string cause = null;
            foreach (var i in newSide ? newOnly : oldOnly)
            {
                var root = new IdeDiff
                {
                    File = d.File, Area = IdeArea.Locals, Category = DiffCategory.Mismatch,
                    Rule = newSide ? DiffRule.ExtraInNew : DiffRule.MissingInNew,
                    Key = owner + "|local|" + name + "|" + i.ToString(CultureInfo.InvariantCulture),
                    Line = (newSide ? news[i] : olds[i]).Span.StartLine + 1,
                };
                var c = CauseOf(root, file, facts, occurrenceShift: false);
                if (c == null || !c.StartsWith("xsparser:", StringComparison.Ordinal) || (cause != null && cause != c))
                {
                    return null;
                }
                cause = c;
            }
            return cause;
        }

        /// <summary>The owner's locals named <paramref name="name"/> with a span, in occurrence order (as <see cref="IdeLookup.Local"/>).</summary>
        private static List<IdeLocal> LocalsNamed(IdeFile f, string owner, string name)
            => f.LocalsByEntity.TryGetValue(owner, out var locals) ? locals.Where(l => (l.Name ?? "") == name && l.Span != null).ToList() : new List<IdeLocal>();

        /// <summary>The occurrences of <paramref name="locals"/> whose start line less <paramref name="shift"/> the other side's lines do not hold (as a multiset).</summary>
        private static List<int> OneSided(List<IdeLocal> locals, IEnumerable<int> otherLines, int shift)
        {
            var counts = new Dictionary<int, int>();
            foreach (var line in otherLines)
            {
                counts[line] = counts.TryGetValue(line, out int n) ? n + 1 : 1;
            }
            var result = new List<int>();
            for (int i = 0; i < locals.Count; i++)
            {
                int line = locals[i].Span.StartLine - shift;
                if (counts.TryGetValue(line, out int n) && n > 0)
                {
                    counts[line] = n - 1;
                }
                else
                {
                    result.Add(i);
                }
            }
            return result;
        }

        /// <summary>The local's name (sixth key part) of a Locals key; null otherwise.</summary>
        private static string LocalNameOf(string key)
        {
            var parts = key?.Split('|');
            return parts != null && parts.Length == 7 && parts[4] == "local" ? parts[5] : null;
        }

        /// <summary>The old owner of the Locals diff has a local starting on <paramref name="line"/> (named <paramref name="name"/> when given).</summary>
        private static bool OldOwnerHasLocalOnLine(IdeDiff d, FileContext file, int line, string name)
        {
            var owner = IdeLookup.EntityKeyOf(d);
            return owner != null && file.OldFile.LocalsByEntity.TryGetValue(owner, out var locals)
                && locals.Exists(l => l.Span != null && l.Span.StartLine == line && (name == null || string.Equals(l.Name, name, StringComparison.OrdinalIgnoreCase)));
        }

        /// <summary>
        /// Q59, see <see cref="LocalStatementQuirk"/>. The quirk only adds locals to the old owner, so it explains a MissingInNew
        /// (the added local itself) or a Value diff (the occurrence shift it causes), never an ExtraInNew; and only when, among the
        /// owner's old locals of that name in occurrence order, one at an index up to the key's occurrence k lies inside a local
        /// function (an owner's own local before the local function's one is not explained).
        /// </summary>
        private static bool IsLocalFunctionLocalOfOwner(IdeDiff d, FileContext file, string name)
        {
            var ownerKey = IdeLookup.EntityKeyOf(d);
            // a local function owner too, for the locals of a local function nested in it
            if (name == null || ownerKey == null
                || (d.Rule != DiffRule.MissingInNew && d.Rule != DiffRule.Value) || !(LocalOccurrenceOf(d.Key) is int k))
            {
                return false;
            }
            var owner = file.New.Get(ownerKey);
            if (owner?.Span == null || !file.OldFile.LocalsByEntity.TryGetValue(ownerKey, out var oldLocals))
            {
                return false;
            }
            var localFunctions = file.New.Keys.Select(file.New.Get)
                .Where(e => IsLocalFunctionKind(e.Kind) && e.Span != null && (e.ParentPath ?? "") == (owner.ParentPath ?? "")
                    && e.Span.Start > owner.Span.Start && e.Span.Start <= owner.Span.Stop)
                .ToList();
            // the same order as IdeLookup.Local: the old locals of that name, occurrence 0..k
            return localFunctions.Count > 0 && oldLocals.Where(l => (l.Name ?? "") == name).Take(k + 1)
                .Any(l => l.Span != null && localFunctions.Exists(f => f.Span.Start <= l.Span.Start && l.Span.Start <= f.Span.Stop));
        }

        /// <summary>The occurrence (seventh key part) of a Locals key; null otherwise.</summary>
        private static int? LocalOccurrenceOf(string key)
        {
            var parts = key?.Split('|');
            return parts != null && parts.Length == 7 && parts[4] == "local"
                && int.TryParse(parts[6], NumberStyles.Integer, CultureInfo.InvariantCulture, out int k) ? k : (int?)null;
        }

        private static bool IsLocalFunctionKind(string kind) => kind == "LocalFunc" || kind == "LocalProc";

        /// <summary>
        /// Q47: XsParser puts the INIT/EXIT token of an <c>INIT PROCEDURE</c> / <c>EXIT PROCEDURE</c> instead of
        /// PROCEDURE into BlockTokens. A blockTokens[0].type or .start diff whose old first block token is INIT or EXIT and whose
        /// new one is PROCEDURE or FUNCTION.
        /// </summary>
        private static bool IsInitExitBlockToken(IdeDiff d, FileContext file)
        {
            if (d.Rule != DiffRule.Value || (d.Field != "blockTokens[0].type" && d.Field != "blockTokens[0].start"))
            {
                return false;
            }
            var o = file.Old.Get(d.Key);
            var n = file.New.Get(d.Key);
            if (o == null || n == null || o.BlockTokens.Count == 0 || n.BlockTokens.Count == 0)
            {
                return false;
            }
            var oldType = o.BlockTokens[0].Type;
            var newType = n.BlockTokens[0].Type;
            return (oldType == "INIT" || oldType == "EXIT") && (newType == "PROCEDURE" || newType == "FUNCTION");
        }

        /// <summary>
        /// Q62: the namespace XsParser gives a LOCAL FUNCTION/PROCEDURE misses the enclosing namespaces (it is the
        /// owner type's name plus the member): a namespace diff of a LocalFunc/LocalProc whose New is the enclosing namespaces
        /// plus "." plus Old. The enclosing namespaces are the namespace of the local
        /// function's type on the new side.
        /// </summary>
        private static bool IsLocalFunctionNamespace(IdeDiff d, FileContext file)
        {
            if (d.Rule != DiffRule.Value || d.Field != "namespace" || !IsLocalFunctionKind(IdeLookup.KindOf(d)) || string.IsNullOrEmpty(d.Old) || d.New == null)
            {
                return false;
            }
            var ns = file.New.Get(file.New.ParentKey(d.Key))?.Namespace;
            return !string.IsNullOrEmpty(ns) && d.New == ns + "." + d.Old;
        }

        /// <summary>
        /// Q65: XsParser.ParseParameterList reads a default value with ParseExpressionAsTokens, which stops only at
        /// AS, IS or a comma at nesting 0: the ')' that closes the list takes the nesting below 0, so the default of an untyped
        /// last parameter runs on over the ')' to the end of the line (C654 <c>n := -2L)</c>), and an IN/OUT/REF behind a default
        /// is swallowed too (Array.prg <c>uValue := NIL IN USUAL</c>; paramKind stays 0). A parameters[k] diff whose old default
        /// value is the new one plus a rest that starts with ')' or IN/OUT/REF.
        /// </summary>
        private static bool IsDefaultValueRunOn(IdeDiff d, FileContext file)
        {
            if (d.Rule != DiffRule.Value || !(ParameterIndex(d.Field) is int k))
            {
                return false;
            }
            var o = file.Old.Get(d.Key);
            var n = file.New.Get(d.Key);
            if (o?.Parameters == null || n?.Parameters == null || k >= o.Parameters.Count || k >= n.Parameters.Count)
            {
                return false;
            }
            var oldDefault = o.Parameters[k].DefaultValue;
            var newDefault = n.Parameters[k].DefaultValue;
            return !string.IsNullOrEmpty(oldDefault) && !string.IsNullOrEmpty(newDefault) && oldDefault.Length > newDefault.Length
                && oldDefault.StartsWith(newDefault, StringComparison.Ordinal) && DefaultValueRunOn.IsMatch(oldDefault.Substring(newDefault.Length));
        }

        private static readonly Regex DefaultValueRunOn = new Regex(@"^\s*(\)|(IN|OUT|REF)\b)", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q65, the entity's own type (Array.prg AScan once its UDC line is supported): the default value that runs on over
        /// the ')' also takes the AS clause of the function, so XsParser has no return type. A typeName diff of an entity one of whose
        /// parameters has the run-on default of <see cref="IsDefaultValueRunOn"/> whose rest holds <c>) AS</c> and the new type name.
        /// </summary>
        private static bool IsReturnTypeLostToRunOn(IdeDiff d, FileContext file)
        {
            if (d.Rule != DiffRule.Value || d.Field != "typeName" || string.IsNullOrEmpty(d.New))
            {
                return false;
            }
            var o = file.Old.Get(d.Key);
            var n = file.New.Get(d.Key);
            if (o?.Parameters == null || n?.Parameters == null)
            {
                return false;
            }
            for (int k = 0; k < o.Parameters.Count && k < n.Parameters.Count; k++)
            {
                var oldDefault = o.Parameters[k].DefaultValue;
                var newDefault = n.Parameters[k].DefaultValue;
                if (string.IsNullOrEmpty(oldDefault) || string.IsNullOrEmpty(newDefault) || oldDefault.Length <= newDefault.Length
                    || !oldDefault.StartsWith(newDefault, StringComparison.Ordinal))
                {
                    continue;
                }
                var rest = oldDefault.Substring(newDefault.Length);
                if (DefaultValueRunOn.IsMatch(rest)
                    && Regex.IsMatch(rest, @"\)\s*AS\s+" + Regex.Escape(d.New) + @"\s*$", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant))
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>
        /// Q73: XsParser.IsStartOfEntity reads the token behind the command word of a command line, so the
        /// standard header's <c>COPY STRUCTURE [EXTENDED] TO x ...</c> is a STRUCTURE entity named by the next token (TO, EXTENDED), which
        /// ends the entity around the line; the new parser keeps the line an opaque UDC statement. The Entities MissingInNew of such an
        /// old Structure (its start line is a COPY STRUCTURE line), and a span end diff of the entity whose next old entity it is.
        /// In FoxPro files <see cref="IsUdcCommandEntityDiff"/> (in <see cref="FoxQuirk"/>) takes the same mechanism for
        /// any command word and entity keyword (<c>CLEAR CLASS xyz</c>), COPY STRUCTURE included.
        /// </summary>
        private static bool IsCommandLineStructure(IdeDiff d, FileContext file, OldFacts facts)
        {
            string key;
            if (d.Rule == DiffRule.MissingInNew)
            {
                key = d.Key;
            }
            else if (d.Rule == DiffRule.Value && d.Field != null && SpanEndFields.Contains(d.Field) && file.NextOldEntityIsMissing(d.Key))
            {
                key = file.Old.NextKey(d.Key);
            }
            else
            {
                return false;
            }
            var e = file.Old.Get(key);
            return e?.Span != null && e.Kind == "Structure" && CopyStructureLine.IsMatch(facts.LineText(e.Span.StartLine) ?? "");
        }

        private static readonly Regex CopyStructureLine = new Regex(@"^\s*COPY\s+STRUCTURE\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q67: an END &lt;member&gt; line with no open entity of that kind pops every entity of XsParser's entity
        /// stack and ends each before the line (XsParser.prg:329-350, the loop Q63 is the local-function case of): a stray
        /// END METHOD behind a member that a class-variable line already ended (the FoxPro memvar test files)
        /// ends the class there, and the later members lose their parent. A span end or new END block token diff of a type whose
        /// old block tokens have no END and whose old end line is followed (after blank lines) by an END &lt;member&gt; line.
        /// </summary>
        private static bool IsTypeClosedByStrayEnd(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule != DiffRule.Value || d.Field == null
                || !(SpanEndFields.Contains(d.Field) || (d.Field.StartsWith("blockTokens[", StringComparison.Ordinal) && d.Old == null)))
            {
                return false;
            }
            return IsClosedByStrayEnd(file.Old.Get(d.Key), facts);
        }

        /// <summary>
        /// The old type <paramref name="o"/> (a type kind or Namespace) has no END block token and its old end line is followed, after
        /// blank lines, by an END &lt;member&gt; line (<see cref="IsTypeClosedByStrayEnd"/>).
        /// </summary>
        private static bool IsClosedByStrayEnd(IdeEntity o, OldFacts facts)
        {
            if (o?.Span == null || !(EntityIndex.IsTypeKind(o.Kind) || o.Kind == "Namespace") || o.BlockTokens.Exists(t => t.Type == "END"))
            {
                return false;
            }
            for (int line = o.Span.EndLine + 1; ; line++)
            {
                var text = facts.LineText(line);
                if (text == null)
                {
                    return false;
                }
                if (text.Trim().Length > 0)
                {
                    return StrayEndLine.IsMatch(text);
                }
            }
        }

        /// <summary>
        /// XsParser adds a (Global Scope) Namespace entity to a file without entities (XsParser.prg:437-446: "at least one entity that
        /// represents the global namespace", its range the first to the last token); the adapter adds none. An Entities MissingInNew of
        /// <c>|Namespace|(Global Scope)|0</c> when that is the only old entity and the new side has none: Q20
        /// when the preprocessor excludes all of the file's code (a file entirely inside a false #ifdef: the range runs over the excluded
        /// lines, whose EOS stays on the default channel); Q75 for a file without code (comments only). Null otherwise.
        /// </summary>
        private static string GlobalScopeQuirk(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.MissingInNew || d.Key != "|Namespace|(Global Scope)|0"
                || file.OldFile.Entities.Count != 1 || file.NewFile.Entities.Count != 0)
            {
                return null;
            }
            if (facts.AllCodeExcluded())
            {
                return Q20;
            }
            return facts.HasActiveCode() ? null : Q75;
        }

        /// <summary>
        /// Q21: a /// doc comment in front of an #ifdef ... #else region is lost for the entity of the active branch
        /// (XsParser drops it); the new side attaches it across the excluded text. An Entities xmlComments diff (Old empty, New not) or
        /// startOfXmlComments diff (Old 0) of an entity whose new doc comment starts on a line D (startOfXmlComments) above its old start
        /// line S, with a line of excluded code between them.
        /// </summary>
        private static bool IsDocCommentAcrossExcludedCode(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value
                || !((d.Field == "xmlComments" && string.IsNullOrEmpty(d.Old) && !string.IsNullOrEmpty(d.New)) || (d.Field == "startOfXmlComments" && d.Old == "0")))
            {
                return false;
            }
            var o = file.Old.Get(d.Key);
            var n = file.New.Get(d.Key);
            if (o?.Span == null || n == null || string.IsNullOrEmpty(n.XmlComments) || n.StartOfXmlComments >= o.Span.StartLine)
            {
                return false;
            }
            for (int line = n.StartOfXmlComments + 1; line < o.Span.StartLine; line++)
            {
                if (facts.IsExcludedLine(line))
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>
        /// Q69 (C893): XsParser has no tuple types: behind AS/REF/OUT it reads no type at "(" (USUAL / OBJECT) or takes TUPLE
        /// as the type name and stops in front of "(", so the member's return type, its later parameters and the rest of its sourceCode
        /// are lost, and a local gets the missing type or TUPLE. The new side keeps the tuple type: "(" or "TUPLE(" with a comma inside.
        /// <list type="bullet">
        /// <item>Entities: a parameter k of the new entity has a tuple type the old parameter k lacks; a typeName, sourceCode or
        /// callingConvention diff of that entity or a parameters[j] diff with j at or after k. Or the new return type is a tuple type: a
        /// typeName diff, or a sourceCode diff whose New extends Old.</item>
        /// <item>Locals: a typeName diff whose New is a tuple type and whose Old is the dialect's missing type or New up to its "(";
        /// the local's other diffs follow (<see cref="AdoptTypeTextSiblingCauses"/>).</item>
        /// </list>
        /// </summary>
        private static bool IsTupleTypeQuirk(IdeDiff d, FileContext file)
        {
            if (d.Rule != DiffRule.Value || d.Field == null)
            {
                return false;
            }
            if (d.Area == IdeArea.Locals)
            {
                if (d.Field != "typeName" || d.New == null || !TupleType.IsMatch(d.New))
                {
                    return false;
                }
                var old = d.Old ?? "";
                return string.Equals(old, XsParserConventions.MissingLocalType(file.NewFile.Dialect ?? file.OldFile.Dialect), StringComparison.OrdinalIgnoreCase)
                    || (old.Length > 0 && d.New.StartsWith(old, StringComparison.OrdinalIgnoreCase) && d.New.Substring(old.Length).TrimStart().StartsWith("(", StringComparison.Ordinal));
            }
            if (d.Area != IdeArea.Entities)
            {
                return false;
            }
            var o = file.Old.Get(d.Key);
            var n = file.New.Get(d.Key);
            if (o == null || n == null)
            {
                return false;
            }
            int k = n.Parameters.FindIndex(p => p.TypeName != null && TupleType.IsMatch(p.TypeName));
            if (k >= 0 && k < o.Parameters.Count && string.Equals(o.Parameters[k].TypeName, n.Parameters[k].TypeName, StringComparison.Ordinal))
            {
                k = -1;     // XsParser read this tuple parameter
            }
            bool tupleReturn = n.TypeName != null && TupleType.IsMatch(n.TypeName);
            if (d.Field == "typeName" || d.Field == "callingConvention")
            {
                return k >= 0 || (tupleReturn && d.Field == "typeName");
            }
            if (d.Field == "sourceCode")
            {
                return (k >= 0 || tupleReturn) && d.Old != null && d.New != null && d.New.StartsWith(d.Old, StringComparison.Ordinal);
            }
            return k >= 0 && ParameterIndex(d.Field) is int j && j >= k;
        }

        private static readonly Regex TupleType = new Regex(@"\A\s*(TUPLE\s*)?\(.*,.*\)\s*\z", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant | RegexOptions.Singleline);

        private static readonly Regex StrayEndLine = new Regex(@"^\s*END\s+(METHOD|ACCESS|ASSIGN|CONSTRUCTOR|DESTRUCTOR|OPERATOR|PROPERTY|EVENT|FUNCTION|PROCEDURE)\b",
            RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>Two '&lt;' in front of the first '&gt;': a generic argument list nested in another one.</summary>
        private static readonly Regex NestedGenericOpen = new Regex(@"^[^>]*<[^<>]*<", RegexOptions.CultureInvariant);
        /// <summary>A nested generic argument list in a type position (behind AS), not '&lt;&lt;' operators.</summary>
        private static readonly Regex TypeWithNestedGeneric = new Regex(@"\bAS\s+[\w.:]+\s*<[^<>]*<", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        /// <summary>A generic argument list nested in another one and closed together with it by '&gt;&gt;'.</summary>
        private static readonly Regex NestedShiftClose = new Regex(@"<[^<>]*<[^<>]*>>", RegexOptions.CultureInvariant);

        /// <summary>
        /// Q22, the forms behind '&gt;&gt;' and the nameless field. ParseTypeSuffix reads a generic argument list up to the
        /// first GT token without counting nested lists (XsParser.prg:2807-2815); '&gt;&gt;' is one RSHIFT token, so behind it the
        /// list runs on to the next '&gt;' of the line or to its end, and a nested list cut at its first '&gt;' leaves the rest of
        /// the declaration to the next declarator. On an entity whose start line holds a nested generic argument list:
        /// <list type="bullet">
        /// <item>with '&gt;&gt;' on the line: a typeName diff whose Old is the dialect's missing type (the return type is lost), or a
        /// parameters[k] diff without Old (the parameter is lost);</item>
        /// <item>an Entities MissingInNew of an old Field without a name (XsParser's declarator from the rest of the cut type).</item>
        /// </list>
        /// </summary>
        private static bool IsNestedGenericLoss(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Entities)
            {
                return false;
            }
            if (d.Rule == DiffRule.MissingInNew)
            {
                // a field without a name, or a second declarator behind a field of the same line on the new side
                var o = file.Old.Get(d.Key);
                return o?.Span != null && o.Kind == "Field" && TypeWithNestedGeneric.IsMatch(facts.LineText(o.Span.StartLine) ?? "")
                    && (string.IsNullOrEmpty(o.Name) || file.NewFile.Entities.Exists(e => e.Span != null && e.Span.StartLine == o.Span.StartLine && e.Span.Start < o.Span.Start));
            }
            if (d.Rule != DiffRule.Value || d.Field == null)
            {
                return false;
            }
            // a tuple type with a generic inside a generic: the cut of Q22 and the lost blanks of Q69's generic form
            if ((d.Field == "typeName" || d.Field.EndsWith("].typeName", StringComparison.Ordinal)) && d.Old != null && d.New != null
                && NestedGenericOpen.IsMatch(d.Old) && d.Old.IndexOf('>') == d.Old.Length - 1)
            {
                var squeezed = Regex.Replace(d.New, @"\s+", "");
                if (squeezed.Length > d.Old.Length && squeezed.StartsWith(d.Old, StringComparison.Ordinal))
                {
                    return true;
                }
            }
            var n = file.New.Get(d.Key);
            // the declaration may continue from an attribute line in front of it
            var line = n?.Span == null ? "" : ContinuedForwardText(facts, n.Span.StartLine);
            // a nested argument list closed by '>>' anywhere on the declaration (an earlier simple generic may come first)
            if (!NestedShiftClose.IsMatch(line))
            {
                return false;
            }
            if (d.Field == "typeName")
            {
                return d.New != null && string.Equals(d.Old, XsParserConventions.MissingLocalType(file.NewFile.Dialect ?? file.OldFile.Dialect), StringComparison.OrdinalIgnoreCase);
            }
            return d.Old == null && d.New != null && Regex.IsMatch(d.Field, @"^parameters\[\d+\]$", RegexOptions.CultureInvariant);
        }

        /// <summary>
        /// Q16, the field form: ParseExpressionAsTokens counts '&lt;' and '&gt;' as brackets (XsParser.prg:2829-2840), so a '&gt;' operator in
        /// a field's initializer (<c>{|x| x &gt; 5}</c>) leaves the nesting count off and the AS clause is read into the value: the
        /// type is the dialect's missing type. A typeName diff whose Old is the missing type and whose old entity's value ends with
        /// AS plus the new type (blanks ignored), and the value diff whose Old is New plus that AS clause.
        /// </summary>
        private static bool IsAsClauseInValue(IdeDiff d, FileContext file)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value)
            {
                return false;
            }
            var o = file.Old.Get(d.Key);
            var n = file.New.Get(d.Key);
            if (o?.Value == null || string.IsNullOrEmpty(n?.TypeName))
            {
                return false;
            }
            string Squeeze(string s) => Regex.Replace(s ?? "", @"\s+", "");
            if (!Squeeze(o.Value).EndsWith("AS" + Squeeze(n.TypeName), StringComparison.OrdinalIgnoreCase))
            {
                return false;
            }
            // the mechanism: a '<' or '>' in the initializer in front of the AS clause
            int asAt = o.Value.LastIndexOf(" AS ", StringComparison.OrdinalIgnoreCase);
            if (asAt < 0 || o.Value.Substring(0, asAt).IndexOfAny(new[] { '<', '>' }) < 0)
            {
                return false;
            }
            if (d.Field == "typeName")
            {
                return string.Equals(d.Old, XsParserConventions.MissingLocalType(file.NewFile.Dialect ?? file.OldFile.Dialect), StringComparison.OrdinalIgnoreCase);
            }
            return d.Field == "value" && d.Old != null && d.New != null && d.Old.StartsWith(d.New, StringComparison.Ordinal)
                && Regex.IsMatch(d.Old.Substring(d.New.Length), @"^\s+AS\s", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        }

        /// <summary>
        /// Q69, the generic form: inside a generic argument list XsParser concatenates the token texts without blanks
        /// (ParseTypeSuffix), so a tuple type there loses the blanks of its element declarations. A typeName or
        /// parameters[k].typeName diff whose Old is New without blanks and whose New holds a '(' inside a '&lt;'.
        /// </summary>
        private static bool IsTupleInGenericBlanks(IdeDiff d)
        {
            if (d.Rule != DiffRule.Value || d.Field == null || d.Old == null || d.New == null
                || !(d.Field == "typeName" || (d.Field.StartsWith("parameters[", StringComparison.Ordinal) && d.Field.EndsWith("].typeName", StringComparison.Ordinal))))
            {
                return false;
            }
            int lt = d.New.IndexOf('<');
            return lt >= 0 && d.New.IndexOf('(', lt) > lt && d.Old != d.New && d.Old == Regex.Replace(d.New, @"\s+", "");
        }

        /// <summary>
        /// The type-text quirks of XsParser.ParseTypeName and ParseTypeDef, recognised by the shape of a Value diff
        /// whose new value extends the old one: <c>rest</c> is New without the Old prefix.
        /// <list type="bullet">
        /// <item>Q22 (a generic argument list closes at the first '&gt;'): typeName/baseTypeName/parameters[i].typeName/sourceCode; Old
        /// contains '&lt;' and rest, without leading blanks, starts with '&gt;'.</item>
        /// <item>Q23 (a rank after a generic type is dropped): the same fields; Old ends with '&gt;' and rest starts with '['.</item>
        /// <item>Q24 (GLOBAL:: is not read): the same fields; Old ends with GLOBAL (ignoring case) and rest starts with "::".</item>
        /// <item>Q27 (only the first INTERFACE parent is read): the old entity is an Interface; field interfaces with an empty
        /// Old, or sourceCode whose rest starts with ','.</item>
        /// <item>Q28 (NEW() is not consumed, later WHERE clauses are lost): constraints whose Old ends with NEW() and whose rest
        /// starts with ','; or sourceCode whose rest starts with NEW( (ignoring case).</item>
        /// </list>
        /// </summary>
        private static string TypeTextQuirk(IdeDiff d, FileContext file)
        {
            if (d.Rule != DiffRule.Value || d.Field == null || d.New == null)
            {
                return null;
            }
            var field = d.Field;
            var old = d.Old ?? "";
            if (field == "interfaces" && d.Area == IdeArea.Entities && old.Length == 0 && file.Old.Get(d.Key)?.Kind == "Interface")
            {
                return Q27;
            }
            if (!d.New.StartsWith(old, StringComparison.Ordinal) || d.New.Length == old.Length || old.Length == 0)
            {
                return null;
            }
            var rest = d.New.Substring(old.Length);
            var restTrimmed = rest.TrimStart(' ', '\t');
            var oldTrimmed = old.TrimEnd(' ', '\t');
            if (field == "constraints")
            {
                return oldTrimmed.EndsWith("NEW()", StringComparison.OrdinalIgnoreCase) && restTrimmed.StartsWith(",", StringComparison.Ordinal) ? Q28 : null;
            }
            bool typeField = field == "typeName" || field == "baseTypeName" || field == "interfaces"
                || (field.StartsWith("parameters[", StringComparison.Ordinal) && field.EndsWith("].typeName", StringComparison.Ordinal));
            if (!typeField && field != "sourceCode")
            {
                return null;
            }
            if (old.IndexOf('<') >= 0 && restTrimmed.StartsWith(">", StringComparison.Ordinal)) return Q22;
            // the comma form, a nested list cut at its first '>' and the outer list's next argument lost
            if (NestedGenericOpen.IsMatch(old) && oldTrimmed.EndsWith(">", StringComparison.Ordinal) && restTrimmed.StartsWith(",", StringComparison.Ordinal)) return Q22;
            // the generic argument list is the one suffix XsParser reads, so a qualified name behind it is dropped too
            if (oldTrimmed.EndsWith(">", StringComparison.Ordinal) && (rest.StartsWith("[", StringComparison.Ordinal) || rest.StartsWith(".", StringComparison.Ordinal))) return Q23;
            if (oldTrimmed.EndsWith("GLOBAL", StringComparison.OrdinalIgnoreCase) && rest.StartsWith("::", StringComparison.Ordinal)) return Q24;
            if (field == "sourceCode")
            {
                if (restTrimmed.StartsWith(",", StringComparison.Ordinal) && d.Area == IdeArea.Entities && file.Old.Get(d.Key)?.Kind == "Interface") return Q27;
                if (restTrimmed.StartsWith("NEW(", StringComparison.OrdinalIgnoreCase)) return Q28;
            }
            return null;
        }

        /// <summary>
        /// Q34: XsParser's CustomAttributes is TokensAsString(aAttribs), which includes the leading trivia of the
        /// first "[" (doc comments, comments, #region lines; Q7 was the doc-comment case). An Entities customAttributes Value
        /// diff whose Old ends with New and whose Old prefix in front of New is only blanks, line breaks, comments (//, ///,
        /// /* */) and lines starting with "#".
        /// </summary>
        private static bool IsLeadingTriviaCustomAttributes(IdeDiff d)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value || d.Field != "customAttributes"
                || string.IsNullOrEmpty(d.Old) || string.IsNullOrEmpty(d.New) || d.Old.Length <= d.New.Length
                || !d.Old.EndsWith(d.New, StringComparison.Ordinal))
            {
                return false;
            }
            return IsTriviaPrefix(d.Old.Substring(0, d.Old.Length - d.New.Length), foxComments: false);
        }

        /// <summary>
        /// <paramref name="prefix"/> is only blanks, line breaks, comments (//, ///, /* */) and lines starting with "#" (Q34); with
        /// <paramref name="foxComments"/> also FoxPro comment lines (a line starting with "*", a "&amp;&amp;" comment;
        /// FoxPro files only).
        /// </summary>
        private static bool IsTriviaPrefix(string prefix, bool foxComments)
        {
            bool trivia = false;
            int p = 0;
            while (p < prefix.Length)
            {
                char c = prefix[p];
                if (c == ' ' || c == '\t' || c == '\r' || c == '\n')
                {
                    p++;
                    continue;
                }
                if (c == '/' && p + 1 < prefix.Length && prefix[p + 1] == '*')
                {
                    int close = prefix.IndexOf("*/", p + 2, StringComparison.Ordinal);
                    if (close < 0)
                    {
                        return false;
                    }
                    p = close + 2;
                }
                else if ((c == '/' && p + 1 < prefix.Length && prefix[p + 1] == '/') || c == '#'
                    || (foxComments && (c == '*' || (c == '&' && p + 1 < prefix.Length && prefix[p + 1] == '&'))))
                {
                    while (p < prefix.Length && prefix[p] != '\r' && prefix[p] != '\n')
                    {
                        p++;
                    }
                }
                else
                {
                    return false;
                }
                trivia = true;
            }
            return trivia;
        }

        /// <summary>
        /// Q39 and Q32: the old entity has a parameter without a name. When the new side's parameter at that index
        /// has no name either it is the varargs "..." (Q39: ParseParameterList adds a nameless parameter from "..." back to
        /// the comma and stops without consuming it); otherwise a parameter whose name is a keyword that IsId rejects, such
        /// as record, binary or nInt (Q32). Either way XsParser loses the rest of the header: the diff is a typeName,
        /// sourceCode or (the STRICT of a varargs _DLL FUNCTION) callingConvention diff of that entity, or a
        /// parameters[j].* diff with j at or after the nameless parameter.
        /// </summary>
        private static string NamelessParameterQuirk(IdeDiff d, FileContext file)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value || d.Field == null)
            {
                return null;
            }
            var e = file.Old.Get(d.Key);
            int k = e?.Parameters == null ? -1 : e.Parameters.FindIndex(p => string.IsNullOrEmpty(p.Name));
            if (k < 0)
            {
                return null;
            }
            bool field = d.Field == "typeName" || d.Field == "sourceCode" || d.Field == "callingConvention"
                || (ParameterIndex(d.Field) is int j && j >= k);
            if (!field)
            {
                return null;
            }
            // both give the nameless old parameter a backwards span; the new side tells them apart: the adapter writes the
            // varargs parameter without a name (Q39) and the keyword-named one with its name (Q32)
            var n = file.New.Get(d.Key);
            return n?.Parameters != null && k < n.Parameters.Count && string.IsNullOrEmpty(n.Parameters[k].Name) ? Q39 : Q32;
        }

        /// <summary>
        /// Q40: ParseTypeParameterConstraints appends a blank after every part and member signatures keep it
        /// (types are trimmed): a constraints Value diff whose Old is New plus trailing blanks.
        /// </summary>
        private static bool IsConstraintTrailingBlank(IdeDiff d)
        {
            return d.Rule == DiffRule.Value && d.Field == "constraints" && !string.IsNullOrEmpty(d.Old) && d.New != null
                && d.Old.Length > d.New.Length && d.Old.TrimEnd(' ') == d.New;
        }

        /// <summary>
        /// Q16: ParseExpressionAsTokens counts '&lt;' and '&gt;' as brackets, so a local's expression text is cut
        /// at a comma behind a comparison (Old has '&lt;' or '&gt;' and more opening than closing brackets, New
        /// starts with Old and the rest starts with ','), or
        /// swallows the AS clause behind it (New has '&lt;' or '&gt;', Old starts with New and the rest starts with AS). A
        /// Locals expression Value diff; the local's span and type diffs follow (<see cref="AdoptTypeTextSiblingCauses"/>).
        /// </summary>
        private static bool IsExpressionCutAtComparison(IdeDiff d)
        {
            if (d.Area != IdeArea.Locals || d.Rule != DiffRule.Value || d.Field != "expression" || string.IsNullOrEmpty(d.Old) || string.IsNullOrEmpty(d.New))
            {
                return false;
            }
            if (d.New.Length > d.Old.Length && d.New.StartsWith(d.Old, StringComparison.Ordinal))
            {
                // the cut lies inside a bracket that is still open in Old (IIF(n > 0, ...): XsParser's '>' took
                // the nesting back to 0 in front of the comma); a comma at nesting 0 is a declarator list, not the quirk
                // a /* */ comment or a ';' continuation may lie between the cut and the comma
                return d.Old.IndexOfAny(new[] { '<', '>' }) >= 0 && SkipCommentsAndContinuations(d.New.Substring(d.Old.Length)).StartsWith(",", StringComparison.Ordinal)
                    && Count(d.Old, "([{") > Count(d.Old, ")]}");
            }
            if (d.Old.Length > d.New.Length && d.Old.StartsWith(d.New, StringComparison.Ordinal))
            {
                var rest = d.Old.Substring(d.New.Length).TrimStart(' ', '\t');
                return d.New.IndexOfAny(new[] { '<', '>' }) >= 0 && rest.Length > 3 && rest.StartsWith("AS", StringComparison.OrdinalIgnoreCase) && (rest[2] == ' ' || rest[2] == '\t');
            }
            return false;
        }

        /// <summary>
        /// <paramref name="text"/> without its leading blanks, /* */ comments and ';' line continuations (with a // comment behind
        /// the ';'), which XsParser's token stream does not hold (the Q16 cut form).
        /// </summary>
        private static string SkipCommentsAndContinuations(string text)
        {
            int i = 0;
            while (true)
            {
                while (i < text.Length && (text[i] == ' ' || text[i] == '\t'))
                {
                    i++;
                }
                if (string.CompareOrdinal(text, i, "/*", 0, 2) == 0)
                {
                    int close = text.IndexOf("*/", i + 2, StringComparison.Ordinal);
                    if (close < 0)
                    {
                        return "";
                    }
                    i = close + 2;
                }
                else if (i < text.Length && text[i] == ';')
                {
                    int eol = text.IndexOf('\n', i);
                    var between = eol < 0 ? text.Substring(i + 1) : text.Substring(i + 1, eol - i - 1);
                    var t = between.Trim();
                    if (eol < 0 || (t.Length > 0 && !t.StartsWith("//", StringComparison.Ordinal)))
                    {
                        return text.Substring(i);
                    }
                    i = eol + 1;
                }
                else
                {
                    return text.Substring(i);
                }
            }
        }

        /// <summary>The number of characters of <paramref name="text"/> that are one of <paramref name="chars"/>.</summary>
        private static int Count(string text, string chars) => text.Count(c => chars.IndexOf(c) >= 0);

        /// <summary>
        /// An unattributed diff of the same element as a Q22/Q23/Q24 type-text diff (also a Q69 tuple type) takes its
        /// cause: a parameters[i].* diff takes the cause of parameters[i].typeName of the same key, a Locals Value diff the cause of
        /// the local's typeName.
        /// The span, name and isArray of that parameter or local follow from the shortened type text. Likewise a Locals
        /// Value diff takes the Q16 cause of the local's expression diff, and a Locals Value diff or an Entities
        /// typeName diff takes the Q50 cause of the local's expression or the entity's value diff.
        /// </summary>
        private static void AdoptTypeTextSiblingCauses(IReadOnlyList<IdeDiff> fileDiffs)
        {
            var typeTextCauses = new Dictionary<string, string>(StringComparer.Ordinal);
            var initializerKeys = new HashSet<string>(StringComparer.Ordinal);
            foreach (var d in fileDiffs)
            {
                if (d.Category == DiffCategory.Mismatch && (d.Cause == Q22 || d.Cause == Q23 || d.Cause == Q24 || d.Cause == Q69) && d.Field != null && d.Field.EndsWith("typeName", StringComparison.Ordinal))
                {
                    typeTextCauses[d.Area + "|" + d.Key + "|" + d.Field] = d.Cause;
                }
                if (d.Category == DiffCategory.Mismatch && (d.Cause == Q16 || d.Cause == Q50) && d.Area == IdeArea.Locals)
                {
                    typeTextCauses[d.Area + "|" + d.Key + "|typeName"] = d.Cause;
                }
                if (d.Category == DiffCategory.Mismatch && d.Cause == Q50 && d.Area == IdeArea.Entities)
                {
                    initializerKeys.Add(d.Key);
                }
            }
            foreach (var d in fileDiffs)
            {
                if (d.Category == DiffCategory.Mismatch && (d.Cause == Unattributed || d.Cause == IfRegion || d.Cause == IfContains)
                    && d.Area == IdeArea.Entities && d.Rule == DiffRule.Value && d.Field == "typeName" && initializerKeys.Contains(d.Key ?? ""))
                {
                    d.Cause = Q50;
                }
            }
            if (typeTextCauses.Count == 0)
            {
                return;
            }
            foreach (var d in fileDiffs)
            {
                // if-region and if-contains only say where the diff is; the sibling's quirk says why (as S1 for the rules)
                if (d.Category != DiffCategory.Mismatch || !(d.Cause == Unattributed || d.Cause == IfRegion || d.Cause == IfContains)
                    || d.Rule != DiffRule.Value || d.Field == null)
                {
                    continue;
                }
                string sibling = null;
                if (d.Area == IdeArea.Locals)
                {
                    sibling = "typeName";
                }
                else if (d.Area == IdeArea.Entities && d.Field.StartsWith("parameters[", StringComparison.Ordinal))
                {
                    int close = d.Field.IndexOf(']');
                    sibling = close > 0 ? d.Field.Substring(0, close + 1) + ".typeName" : null;
                }
                if (sibling != null && typeTextCauses.TryGetValue(d.Area + "|" + d.Key + "|" + sibling, out var cause))
                {
                    d.Cause = cause;
                }
            }
        }

        /// <summary>
        /// The residue (the in-scope <c>unattributed</c> lines), each rule checking the quirk's
        /// mechanism on the old and new elements and the source text. It runs behind every earlier quirk rule, so it takes no line
        /// those rules explain.
        /// <list type="bullet">
        /// <item>Q4, the namespace form (the memberless-class ends): a span end diff of an entity that starts inside a
        /// BEGIN NAMESPACE and whose old end lies at or after the namespace's END token, while the new end lies before it
        /// (<see cref="FileContext.OldStopPastNamespaceEnd"/>): the next entity's WithEnd(tokenBefore) crosses the END NAMESPACE line
        /// (XsParser.prg:250-268); a Class has no parent type, so <see cref="Fact.OldStopPastParentEnd"/> does not see it.</item>
        /// <item>Q26, the file-wide form (<see cref="IsFileWideNamespacePopped"/>).</item>
        /// <item>Q46 for a type of any kind behind an END-less VOSTRUCT/UNION (<see cref="IsVoStructNamespaceLost"/>).</item>
        /// <item>Q16, the split form (<see cref="IsLocalSplitAtComparison"/>).</item>
        /// <item>Q79 (<see cref="IsDirectiveResultBlock"/>), Q73 for a block across a COPY STRUCTURE entity
        /// (<see cref="IsBlockAcrossCommandLineStructure"/>), Q80 (<see cref="FileContext.IsReadAsStatement"/>), Q15
        /// (<see cref="IsUdcEndToken"/>), Q31 (<see cref="IsFixedBufferField"/>), Q81 (<see cref="IsLexerTokenText"/>) and Q82
        /// (<see cref="IsEndColumnBehindDelimiters"/>).</item>
        /// </list>
        /// </summary>
        /// <summary>
        /// Q85 and Q86: a span end diff of an entity whose old end lies behind its new end, and the text in between is only
        /// lines of these kinds (the first one the rest of the new end's line, the last one up to the old end):
        /// <list type="bullet">
        /// <item>Q85: blank, a comment, a directive line (<c>#endregion</c>, <c>#endif</c>, <c>#region a; b</c>) or excluded code,
        /// with at least one directive line. XsParser's range of an entity runs to the last end of statement in front of the next
        /// entity; a <c>;</c> in a directive's text is one, and the directive and excluded lines hold no statement.</item>
        /// <item>Q86: blank, a comment or a DECLARE METHOD / ACCESS / ASSIGN line, with at least one DECLARE line and no directive.
        /// DECLARE makes no entity and no statement in XsParser, so it stays in the range of the entity in front of it.</item>
        /// </list>
        /// </summary>
        private static string SpanEndGapQuirk(IdeDiff d, FileContext file, OldFacts facts)
        {
            var o = file.Old.Get(d.Key)?.Span;
            var n = file.New.Get(d.Key)?.Span;
            if (o == null || n == null || o.Stop <= n.Stop)
            {
                return null;
            }
            var lines = facts.Slice(n.Stop + 1, o.Stop + 1).Split('\n');
            int directives = 0, declares = 0;
            for (int i = 0; i < lines.Length; i++)
            {
                var text = lines[i].Trim();
                if (text.Length == 0 || text.StartsWith("//", StringComparison.Ordinal))
                {
                    continue;
                }
                if (text.StartsWith("#", StringComparison.Ordinal))
                {
                    directives++;
                }
                else if (DeclareLine.IsMatch(text))
                {
                    declares++;
                }
                else if (!facts.IsExcludedLine(n.EndLine + i))
                {
                    return null;
                }
            }
            return directives > 0 ? Q85 : declares > 0 ? Q86 : null;
        }

        /// <summary>A DECLARE statement; VO abbreviates the keywords behind it to four letters (<c>declare acces x</c>).</summary>
        private static readonly Regex DeclareLine = new Regex(@"^DECLARE\s+(METH|ACCE|ASSI)\w*\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        private static string ResidueQuirk(IdeDiff d, FileContext file, OldFacts facts, bool spanEnd)
        {
            switch (d.Area)
            {
                case IdeArea.Entities:
                    if (spanEnd && file.OldStopPastNamespaceEnd(d.Key)) return Q4;
                    if (IsFileWideNamespacePopped(d, file)) return Q26;
                    if (IsVoStructNamespaceLost(d, file, anyTypeKind: true)) return Q46;
                    if (d.Rule == DiffRule.ExtraInNew && file.IsReadAsStatement(d.Key)) return Q80;
                    if (spanEnd && file.OldEndRunsOverStatementEntity(d.Key)) return Q80;
                    if (IsUdcEndToken(d, file, facts)) return Q15;
                    if (IsFixedBufferField(d, file, facts)) return Q31;
                    if (IsLexerTokenText(d, file)) return Q81;
                    if (IsEndColumnBehindDelimiters(d, file, facts)) return Q82;
                    if (spanEnd)
                    {
                        var gap = SpanEndGapQuirk(d, file, facts);
                        if (gap != null) return gap;
                    }
                    if (IsModifierNamedMember(d, file, facts)) return Q90;
                    // Q81 for a U+FEFF in front of the entity (a doubled byte order mark), which XsParser's lexer skips
                    if (d.Rule == DiffRule.Value && d.Field == "sourceCode" && d.Old != null && d.New == "﻿" + d.Old) return Q81;
                    if (IsSemicolonEnumMemberColumn(d, file, facts)) return Q82;
                    if (spanEnd && IsLastFunctionHeaderRange(d.Key, file, facts)) return Q91;
                    return null;
                case IdeArea.Blocks:
                    if (IsDirectiveResultBlock(d, file, facts)) return Q79;
                    if (IsBlockAcrossCommandLineStructure(d, file, facts)) return Q73;
                    if (d.Rule == DiffRule.MissingInNew && file.IsStatementEntityBlock(IdeLookup.Block(file.OldFile, d.Key))) return Q80;
                    return null;
                case IdeArea.Locals:
                    if (IsLocalSplitAtComparison(d, file, facts)) return Q16;
                    if (IsLexerTokenText(d, file)) return Q81;
                    // behind the Q16 split form, whose split-off declarator can be the unnamed local
                    if (IsBesideUnnamedLocal(d, file)) return UnnamedLocal;
                    return null;
                default:
                    return null;
            }
        }

        /// <summary>
        /// Q26, the file-wide form (R930): a file-wide <c>NAMESPACE x</c> (no BEGIN, no END tokens) leaves XsParser's
        /// entity stack at the first global member behind it as a BEGIN NAMESPACE does (a namespace has no members, <c>mustPop</c>,
        /// XsParser.prg:274-322; probe: <c>NAMESPACE T</c> / FUNCTION / CLASS C gives C no Namespace, without the FUNCTION it is T), so
        /// the types behind it get no namespace. A namespace diff with an empty Old whose New is the name of such an old Namespace
        /// (first block token NAMESPACE, no END token) that starts before the entity, with an old global member (Function, Procedure,
        /// VOGlobal, VODefine, VODLL) between them.
        /// </summary>
        private static bool IsFileWideNamespacePopped(IdeDiff d, FileContext file)
        {
            if (d.Area != IdeArea.Entities || d.Rule != DiffRule.Value || d.Field != "namespace" || !string.IsNullOrEmpty(d.Old) || string.IsNullOrEmpty(d.New))
            {
                return false;
            }
            var e = file.Old.Get(d.Key);
            if (e?.Span == null)
            {
                return false;
            }
            var entities = file.Old.Keys.Select(file.Old.Get).ToList();
            return entities.Exists(ns => ns.Kind == "Namespace" && ns.Span != null && ns.Span.Start < e.Span.Start && ns.Name == d.New
                && ns.BlockTokens.Count > 0 && ns.BlockTokens[0].Type == "NAMESPACE" && !ns.BlockTokens.Exists(t => t.Type == "END")
                && entities.Exists(g => g.Span != null && string.IsNullOrEmpty(g.ParentPath) && GlobalMemberKinds.Contains(g.Kind ?? "")
                    && ns.Span.Start < g.Span.Start && g.Span.Start < e.Span.Start));
        }

        private static readonly HashSet<string> GlobalMemberKinds = new HashSet<string>(StringComparer.Ordinal)
        {
            "Function", "Procedure", "VOGlobal", "VODefine", "VODLL",
        };

        /// <summary>
        /// Q16, the split form (NtxOrderNavigate.prg <c>VAR lBOF := IIF(SELF:Descending, nRes &gt; 0, nRes &lt; 0)</c>,
        /// Xml.prg <c>FoxXmlColumn{cName, "N", nTotal + iif(nFraction &gt; 0, 1, 0), nFraction}</c>): the comma that ends the cut
        /// expression of the Q16 cut form starts another declarator for XsParser, a local named by the token behind it. A Locals
        /// MissingInNew or Value diff of a local N at occurrence k whose old locals of that name at occurrence 0…k include such a
        /// split-off local: no expression, the text in front of it on its line ends with ',' inside an open bracket
        /// (<see cref="HasOpenBracket"/>) and holds '&lt;' or '&gt;', and the new
        /// owner has no local N on that line (the missing local itself and the occurrence shift it causes).
        /// </summary>
        private static bool IsLocalSplitAtComparison(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Area != IdeArea.Locals || (d.Rule != DiffRule.MissingInNew && d.Rule != DiffRule.Value))
            {
                return false;
            }
            var name = LocalNameOf(d.Key);
            var owner = IdeLookup.EntityKeyOf(d);
            if (name == null || owner == null || !(LocalOccurrenceOf(d.Key) is int k) || !file.OldFile.LocalsByEntity.TryGetValue(owner, out var oldLocals))
            {
                return false;
            }
            file.NewFile.LocalsByEntity.TryGetValue(owner, out var newLocals);
            return oldLocals.Where(l => (l.Name ?? "") == name).Take(k + 1).Any(l =>
            {
                if (l.Span == null || !string.IsNullOrEmpty(l.Expression))
                {
                    return false;
                }
                var line = facts.LineText(l.Span.StartLine);
                if (line == null || l.Span.StartColumn > line.Length)
                {
                    return false;
                }
                // on a continued line the statement in front of the local starts on an earlier line
                var before = (ContinuedStatementText(facts, l.Span.StartLine) + line.Substring(0, l.Span.StartColumn)).TrimEnd();
                return before.EndsWith(",", StringComparison.Ordinal) && before.IndexOfAny(new[] { '<', '>' }) >= 0 && HasOpenBracket(before)
                    && !(newLocals?.Exists(n => n.Span != null && n.Span.StartLine == l.Span.StartLine && (n.Name ?? "") == name) ?? false);
            });
        }

        /// <summary>
        /// The text of the lines in front of the 0-based <paramref name="line"/> that continue into it (each ends with ';', a
        /// trailing // comment aside), from the statement's first line on, without the ';' and the comments; "" when the line
        /// before does not continue (the Q16 split form on a continued line).
        /// </summary>
        private static string ContinuedStatementText(OldFacts facts, int line)
        {
            var parts = new List<string>();
            for (int i = line - 1; i >= 0; i--)
            {
                var text = facts.LineText(i);
                if (text == null)
                {
                    break;
                }
                int comment = text.IndexOf("//", StringComparison.Ordinal);
                var code = (comment >= 0 ? text.Substring(0, comment) : text).TrimEnd();
                if (!code.EndsWith(";", StringComparison.Ordinal))
                {
                    break;
                }
                parts.Insert(0, code.Substring(0, code.Length - 1));
            }
            return string.Concat(parts);
        }

        /// <summary>
        /// <paramref name="text"/> has more opening brackets ( { [ than closing ones outside string literals: the comma at its end lies
        /// inside an open bracket, where only XsParser's '&gt;' took the nesting back to 0 (the Q16 mechanism, as for the cut form).
        /// A comma at nesting 0 is a real declarator list.
        /// </summary>
        private static bool HasOpenBracket(string text)
        {
            int depth = 0;
            for (int i = 0; i < text.Length; i++)
            {
                char c = text[i];
                if (c == '"' || c == '\'')
                {
                    int close = text.IndexOf(c, i + 1);
                    if (close < 0)
                    {
                        break;
                    }
                    i = close;
                }
                else if (c == '(' || c == '{' || c == '[')
                {
                    depth++;
                }
                else if (c == ')' || c == '}' || c == ']')
                {
                    depth--;
                }
            }
            return depth > 0;
        }

        /// <summary>
        /// Q79 (C431): XsParser's blocks pass reads the result text of a <c>#command</c>/<c>#translate</c>
        /// directive as statements, so the block keywords of a result that declares a property (PROPERTY, GET, SET, IF) open blocks there;
        /// the new parser keeps the directive one preprocessor line. A Blocks MissingInNew of an old block without a new block at its
        /// start whose line is a directive line or the continuation of one (the lines above it end with ';' up to a line starting
        /// <c>#command</c>, <c>#xcommand</c>, <c>#translate</c>, ...).
        /// </summary>
        private static bool IsDirectiveResultBlock(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule != DiffRule.MissingInNew)
            {
                return false;
            }
            var u = IdeLookup.Block(file.OldFile, d.Key);
            if (u?.Token == null || file.NewFile.Blocks.Exists(b => b.Token != null && b.Token.Start == u.Token.Start))
            {
                return false;
            }
            int first = u.Token.Line;
            while (first > 0 && (facts.LineText(first - 1) ?? "").TrimEnd().EndsWith(";", StringComparison.Ordinal))
            {
                first--;
            }
            return DirectiveRuleLine.IsMatch(facts.LineText(first) ?? "");
        }

        private static readonly Regex DirectiveRuleLine = new Regex(@"^\s*#\s*[xy]?(comm|tran)[a-z]*\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q73, the blocks form (C831): XsParser clears its block stack at every entity start (XsParser.prg:324), so a
        /// block around a COPY STRUCTURE line, which it takes as a STRUCTURE entity (<see cref="IsCommandLineStructure"/>), loses its
        /// later keywords. A Blocks Value diff of a block B (a child the old side lacks, or closed false → true) when such an old
        /// Structure, an Entities MissingInNew of the file, starts between B's token and the lost child (<see cref="LostChildRange"/>).
        /// </summary>
        private static bool IsBlockAcrossCommandLineStructure(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (!LostChildRange(d, file, out int from, out int to))
            {
                return false;
            }
            return file.Old.Keys.Exists(k =>
            {
                var e = file.Old.Get(k);
                return e.Kind == "Structure" && e.Span != null && from < e.Span.Start && e.Span.Start < to && file.IsMissingEntity(k)
                    && CopyStructureLine.IsMatch(facts.LineText(e.Span.StartLine) ?? "");
            });
        }

        /// <summary>
        /// Q15, the END form (R737 <c>END CLASS&lt;TAB&gt;1</c>): the standard header's
        /// <c>#xcommand END &lt;kw:...CLASS...&gt; &lt;*any*&gt; =&gt; END &lt;kw&gt;</c> (XSharpDefs.xh:81-87) makes the END of an END line
        /// with more tokens behind it a UDC_KEYWORD for XsParser (as Q15's <c>NEXT &lt;*any*&gt;</c>), so IsEndOfEntity does not match
        /// and the entity keeps no END tokens. A blockTokens[i] diff with Old none of an entity without old END tokens, where the new
        /// END token at or before index i stands on a line with a non-comment rest behind <c>END &lt;keyword&gt;</c>.
        /// </summary>
        private static bool IsUdcEndToken(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule != DiffRule.Value || d.Old != null || d.Field == null || !d.Field.StartsWith("blockTokens[", StringComparison.Ordinal)
                || !int.TryParse(d.Field.Substring("blockTokens[".Length).TrimEnd(']'), NumberStyles.None, CultureInfo.InvariantCulture, out int i))
            {
                return false;
            }
            var o = file.Old.Get(d.Key);
            var n = file.New.Get(d.Key);
            if (o == null || n == null || o.BlockTokens.Exists(t => t.Type == "END") || i >= n.BlockTokens.Count)
            {
                return false;
            }
            var end = n.BlockTokens.Take(i + 1).LastOrDefault(t => t.Type == "END");
            return end != null && UdcEndLine.IsMatch(facts.LineText(end.Line) ?? "");
        }

        private static readonly Regex UdcEndLine = new Regex(@"^\s*END\s+[A-Za-z_]\w*[ \t]+(?!//|/\*|&&)\S", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q31 (C556): XsParser.ParseVisibilityAndModifiers has no FIXED case, so in
        /// <c>EXPORT UNSAFE FIXED DIM buf[100] AS BYTE</c> the modifier loop stops at FIXED and XsParser makes a Field named FIXED; the
        /// new side has the field buf. The Entities MissingInNew of an old Field named FIXED on a line with <c>FIXED [DIM] name</c>,
        /// and the ExtraInNew of the new Field of the same parent on that line whose name is that name.
        /// </summary>
        private static bool IsFixedBufferField(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule == DiffRule.MissingInNew)
            {
                var o = file.Old.Get(d.Key);
                var name = FixedBufferName(o, facts);
                return name != null && file.New.Keys.Exists(k => file.IsExtraEntity(k) && IsFieldOnLine(file.New.Get(k), o, name));
            }
            if (d.Rule == DiffRule.ExtraInNew)
            {
                var n = file.New.Get(d.Key);
                return n?.Span != null && file.Old.Keys.Exists(k =>
                {
                    var o = file.Old.Get(k);
                    var name = file.IsMissingEntity(k) ? FixedBufferName(o, facts) : null;
                    return name != null && IsFieldOnLine(n, o, name);
                });
            }
            return false;
        }

        /// <summary>The name behind FIXED [DIM] on the line of an old Field named FIXED; null when <paramref name="o"/> is no such field.</summary>
        private static string FixedBufferName(IdeEntity o, OldFacts facts)
        {
            if (o?.Span == null || o.Kind != "Field" || !string.Equals(o.Name, "FIXED", StringComparison.OrdinalIgnoreCase))
            {
                return null;
            }
            var m = FixedBufferLine.Match(facts.LineText(o.Span.StartLine) ?? "");
            return m.Success ? m.Groups["name"].Value : null;
        }

        private static bool IsFieldOnLine(IdeEntity n, IdeEntity o, string name)
            => n?.Span != null && n.Kind == "Field" && n.Span.StartLine == o.Span.StartLine && (n.ParentPath ?? "") == (o.ParentPath ?? "")
                && string.Equals(n.Name, name, StringComparison.OrdinalIgnoreCase);

        private static readonly Regex FixedBufferLine = new Regex(@"\bFIXED\s+(DIM\s+)?(?!AS\b)(?<name>[A-Za-z_]\w*)", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Q81: XsParser builds its texts (SourceCode, a field's value, a local's expression and the local's
        /// end column) from token texts, and the lexer's text of a number literal drops its '_' digit separators (<c>10_000</c> is
        /// <c>10000</c>) and that of a string literal collapses a doubled quote to one (<c>"a""b"</c> is <c>"a"b"</c>, also in
        /// <c>i"..."</c>); the new side keeps the source text (FptHeaders.prg, R892, UpdatePrg.prg, StringFunctions.prg). A Value
        /// diff whose Old is the lexer text of New (<see cref="LexerText(string)"/>) and differs from it; and a Locals span.endColumn
        /// diff of a local whose old expression is the lexer text of its new one, lower by the characters its last token loses
        /// (span.stop comes from the token's real stop and is not affected).
        /// </summary>
        private static bool IsLexerTokenText(IdeDiff d, FileContext file)
        {
            if (d.Rule != DiffRule.Value || d.Field == null || string.IsNullOrEmpty(d.Old) || string.IsNullOrEmpty(d.New))
            {
                return false;
            }
            if (d.Area == IdeArea.Locals && d.Field == "span.endColumn")
            {
                var o = IdeLookup.Local(file.OldFile, d.Key);
                var n = IdeLookup.Local(file.NewFile, d.Key);
                if (o?.Expression == null || n?.Expression == null || o.Expression == n.Expression)
                {
                    return false;
                }
                return LexerText(n.Expression, out int lastTokenLoss) == o.Expression && lastTokenLoss > 0 && -Delta(d) == lastTokenLoss;
            }
            return d.Old != d.New && LexerText(d.New) == d.Old;
        }

        private static string LexerText(string source) => LexerText(source, out _);

        /// <summary>
        /// The text XsParser's tokens give for <paramref name="source"/>: '"' strings with each doubled quote of the body collapsed,
        /// number literals without '_'; names (also the i/e prefix of a string), single-quoted strings and everything else as is.
        /// <paramref name="lastTokenLoss"/> is the number of characters the last token (blanks aside) loses: XsParser's end column of a
        /// local is its last token's column plus the token text's length (UpdatePrg.prg: three doubled quotes in the expression, two in
        /// the last string, end column 2 lower), its span.stop the token's real stop.
        /// </summary>
        private static string LexerText(string source, out int lastTokenLoss)
        {
            lastTokenLoss = 0;
            var sb = new System.Text.StringBuilder(source.Length);
            int i = 0;
            while (i < source.Length)
            {
                char c = source[i];
                int tokenStart = i, textStart = sb.Length;
                if (c == '"')
                {
                    sb.Append(c);
                    i++;
                    while (i < source.Length)
                    {
                        if (source[i] == '"')
                        {
                            sb.Append('"');
                            if (i + 1 < source.Length && source[i + 1] == '"')
                            {
                                i += 2;     // a doubled quote of the body: one quote
                                continue;
                            }
                            i++;            // the closing quote
                            break;
                        }
                        sb.Append(source[i++]);
                    }
                }
                else if (c == '\'')
                {
                    int close = source.IndexOf('\'', i + 1);
                    int end = close < 0 ? source.Length : close + 1;
                    sb.Append(source, i, end - i);
                    i = end;
                }
                else if (char.IsLetter(c) || c == '_' || c == '@')
                {
                    while (i < source.Length && (char.IsLetterOrDigit(source[i]) || source[i] == '_' || source[i] == '@'))
                    {
                        sb.Append(source[i++]);
                    }
                }
                else if (char.IsDigit(c))
                {
                    while (i < source.Length && (char.IsLetterOrDigit(source[i]) || source[i] == '_' || source[i] == '.'))
                    {
                        if (source[i] != '_')
                        {
                            sb.Append(source[i]);
                        }
                        i++;
                    }
                }
                else
                {
                    sb.Append(c);
                    i++;
                }
                if (c != ' ' && c != '\t')
                {
                    lastTokenLoss = (i - tokenStart) - (sb.Length - textStart);
                }
            }
            return sb.ToString();
        }

        /// <summary>
        /// Q82 (C890/R909 <c>ACCESS A; RETURN "A"</c>, VFP.UI <c>IF x ; y ; ENDIF</c>): the end column XsParser
        /// gives an entity that ends at the line break of a line with ';' statement delimiters is lower by each delimiter and the
        /// blanks behind it (probe: <c>A;RETURN</c> 1, <c>A; RETURN</c> 2, <c>B  ;  RETURN</c> 3, two and three delimiters 4 and 6),
        /// while span.stop is the same. A span.endColumn diff with equal old and new endLine and span.stop where New − Old is that sum
        /// over the old end line (<see cref="DelimiterColumnLoss"/>).
        /// </summary>
        private static bool IsEndColumnBehindDelimiters(IdeDiff d, FileContext file, OldFacts facts)
        {
            if (d.Rule != DiffRule.Value || d.Field != "span.endColumn" || !(Delta(d) is int delta) || delta >= 0)
            {
                return false;
            }
            var o = file.Old.Get(d.Key);
            var n = file.New.Get(d.Key);
            if (o?.Span == null || n?.Span == null || o.Span.Stop != n.Span.Stop || o.Span.EndLine != n.Span.EndLine)
            {
                return false;
            }
            return DelimiterColumnLoss(facts.LineText(o.Span.EndLine)) == -delta;
        }

        /// <summary>
        /// The sum over the ';' statement delimiters of <paramref name="line"/> of one plus the blanks behind each; a ';' in a string
        /// literal or a comment, and one that ends the line (a continuation), does not count.
        /// </summary>
        private static int DelimiterColumnLoss(string line)
        {
            if (line == null)
            {
                return 0;
            }
            int loss = 0;
            for (int i = 0; i < line.Length; i++)
            {
                char c = line[i];
                if (c == '"' || c == '\'')
                {
                    int close = line.IndexOf(c, i + 1);
                    if (close < 0)
                    {
                        break;
                    }
                    i = close;
                }
                else if (c == '/' && i + 1 < line.Length && line[i + 1] == '/')
                {
                    break;
                }
                else if (c == ';')
                {
                    var rest = line.Substring(i + 1).TrimStart(' ', '\t');
                    if (rest.Length == 0 || rest.StartsWith("//", StringComparison.Ordinal))
                    {
                        break;
                    }
                    int blanks = 0;
                    while (i + 1 + blanks < line.Length && (line[i + 1 + blanks] == ' ' || line[i + 1 + blanks] == '\t'))
                    {
                        blanks++;
                    }
                    loss += 1 + blanks;
                }
            }
            return loss;
        }

        private static bool IsCascade(IdeDiff d, FileContext file, OldFacts facts)
        {
            bool missingOrExtra = d.Rule == DiffRule.MissingInNew || d.Rule == DiffRule.ExtraInNew;
            if (d.Area == IdeArea.Locals && missingOrExtra && file.MissingOrExtraEntityKeys.Contains(IdeLookup.EntityKeyOf(d) ?? ""))
            {
                return true;
            }
            if (d.Area == IdeArea.Entities && d.Rule == DiffRule.MissingInNew && file.CascadeMissingKeys.Contains(d.Key ?? ""))
            {
                return true;
            }
            if (d.Area == IdeArea.Entities && d.Rule == DiffRule.ExtraInNew)
            {
                var e = file.New.Get(d.Key);
                if (e?.Span != null && file.PartnerStarts.Contains(e.Span.Start))
                {
                    return true;
                }
                // anchorless: the new side's parent (see the class remarks)
                var parentPath = ParentPathOf(d.Key);
                if (parentPath.Length > 0)
                {
                    var parentKey = file.New.ParentKey(d.Key);
                    if ((parentKey != null && file.MissingOrExtraEntityKeys.Contains(parentKey)) || !file.Old.HasTypePath(parentPath))
                    {
                        return true;
                    }
                }
            }
            // EnumMember: the skipped Enum is always Missing; its members belong to rule 3
            return facts.Has(Fact.ParentKeyDiffers, d) && !facts.Has(Fact.EnumMember, d);
        }

        /// <summary>Old − New of an integer field; null when either is not an integer.</summary>
        private static int? Delta(IdeDiff d)
        {
            return int.TryParse(d.Old, NumberStyles.Integer, CultureInfo.InvariantCulture, out int o)
                && int.TryParse(d.New, NumberStyles.Integer, CultureInfo.InvariantCulture, out int n) ? o - n : (int?)null;
        }

        /// <summary>The first part of an entity key ("" for a global entity or no key).</summary>
        private static string ParentPathOf(string entityKey)
        {
            if (entityKey == null) return "";
            int bar = entityKey.IndexOf('|');
            return bar < 0 ? "" : entityKey.Substring(0, bar);
        }

        /// <summary>The file-level sets the cascade rule needs.</summary>
        private sealed class FileContext
        {
            public readonly EntityIndex Old;
            public readonly EntityIndex New;
            /// <summary>The new side's file (its blocks, for Q42).</summary>
            public readonly IdeFile NewFile;
            /// <summary>The old side's file (its blocks and locals, for the statement quirks).</summary>
            public readonly IdeFile OldFile;
            /// <summary>Keys of the Entities MissingInNew/ExtraInNew diffs of every category.</summary>
            public readonly HashSet<string> MissingOrExtraEntityKeys = new HashSet<string>(StringComparer.Ordinal);
            /// <summary>Entities MissingInNew whose old span start is the start of a new entity with another key.</summary>
            public readonly HashSet<string> CascadeMissingKeys = new HashSet<string>(StringComparer.Ordinal);
            /// <summary>The old span starts of <see cref="CascadeMissingKeys"/>: an Entities ExtraInNew starting there is the partner.</summary>
            public readonly HashSet<int> PartnerStarts = new HashSet<int>();
            /// <summary>Keys of the Entities MissingInNew diffs of every category.</summary>
            private readonly HashSet<string> missingEntityKeys = new HashSet<string>(StringComparer.Ordinal);
            /// <summary>Keys of the Entities ExtraInNew diffs of every category.</summary>
            private readonly HashSet<string> extraEntityKeys = new HashSet<string>(StringComparer.Ordinal);
            /// <summary>See <see cref="IsBehindStrayEnd"/>; built on first use.</summary>
            private HashSet<string> strayEndOrphans;
            /// <summary>Entity key → Q38/Q41 for the Entities MissingInNew/ExtraInNew pairs of <see cref="PairQuirkOf"/>.</summary>
            private readonly Dictionary<string, string> pairQuirks = new Dictionary<string, string>(StringComparer.Ordinal);

            /// <summary>
            /// Q41 and Q38, recognised on an Entities MissingInNew/ExtraInNew pair of the file (any category) and given
            /// to both diffs and to the Locals MissingInNew/ExtraInNew diffs of their owners:
            /// <list type="bullet">
            /// <item>Q41: XsParser merges the parts of a partial class case-insensitively and files the members of a later
            /// part under the first part's spelling (<c>TestClass|Destructor|.dtor|0</c> for a destructor in <c>PARTIAL CLASS
            /// TESTCLASS</c>); the adapter keeps each part's own spelling
            /// (<see cref="IsPartialPartSpelling"/>): the parent segments differ by case only, every other segment is equal, and
            /// the old parent type is partial.</item>
            /// <item>Q38: same parent path and kind; the Missing name N has no '&lt;' and the Extra name starts with N + "&lt;"
            /// and has "&gt;." behind it: ParseSignature reads a generic explicit interface name with ParseQualifiedName, which
            /// stops at '&lt;' (<c>METHOD IEnumerable&lt;T&gt;.GetEnumerator</c> becomes the method IEnumerable).</item>
            /// </list>
            /// </summary>
            public string PairQuirkOf(IdeDiff d)
            {
                if (pairQuirks.Count == 0 || (d.Rule != DiffRule.MissingInNew && d.Rule != DiffRule.ExtraInNew))
                {
                    return null;
                }
                var key = d.Area == IdeArea.Entities ? d.Key : d.Area == IdeArea.Locals ? IdeLookup.EntityKeyOf(d) : null;
                return key != null && pairQuirks.TryGetValue(key, out var quirk) ? quirk : null;
            }

            /// <summary>
            /// The new entity of <paramref name="key"/> ends behind the old end and before the next old entity's XML doc block:
            /// the new side takes the trivia up to that doc block that XsParser leaves out (Q19). The bound is the line of
            /// the doc block's first line (startOfXmlComments, a 0-based line) when it is set, so the new end line must lie
            /// above it; otherwise the next entity's span start.
            /// </summary>
            public bool NewEndInTriviaGap(string key)
            {
                var o = Old.Get(key);
                var n = New.Get(key);
                var next = Old.Get(Old.NextKey(key));
                if (o?.Span == null || n?.Span == null || next?.Span == null || n.Span.Stop <= o.Span.Stop || n.Span.Stop >= next.Span.Start)
                {
                    return false;
                }
                return next.StartOfXmlComments <= 0 || n.Span.EndLine < next.StartOfXmlComments;
            }

            /// <summary>
            /// The entity after <paramref name="key"/> in old order is an Entities MissingInNew diff (any category): the new
            /// parser does not see it, so the new end of <paramref name="key"/> runs over it.
            /// </summary>
            public bool NextOldEntityIsMissing(string key)
            {
                var next = Old.NextKey(key);
                return next != null && missingEntityKeys.Contains(next);
            }

            /// <summary>The entity after <paramref name="key"/> in old order is a USING (Q14a: XsParser adds it without WithEnd).</summary>
            public bool OldNextIsUsing(string key) => Old.Get(Old.NextKey(key))?.Kind == "Using";

            /// <summary><paramref name="key"/> is the key of an Entities MissingInNew diff of the file (any category).</summary>
            public bool IsMissingEntity(string key) => key != null && missingEntityKeys.Contains(key);

            /// <summary><paramref name="key"/> is the key of an Entities ExtraInNew diff of the file (any category).</summary>
            public bool IsExtraEntity(string key) => key != null && extraEntityKeys.Contains(key);

            /// <summary>
            /// Q4, the namespace form (see <see cref="ResidueQuirk"/>): the entity <paramref name="key"/> starts inside an
            /// old Namespace with an END token, its old end lies at or after that END token and its new end before it.
            /// </summary>
            public bool OldStopPastNamespaceEnd(string key)
            {
                var o = Old.Get(key);
                var n = New.Get(key);
                if (o?.Span == null || n?.Span == null)
                {
                    return false;
                }
                return Old.Keys.Exists(k =>
                {
                    var ns = Old.Get(k);
                    var end = ns.Kind == "Namespace" && ns.Span != null && ns.Span.Start < o.Span.Start ? ns.BlockTokens.LastOrDefault(t => t.Type == "END") : null;
                    return end != null && o.Span.Start < end.Start && o.Span.Stop >= end.Start && n.Span.Stop < end.Start;
                });
            }

            /// <summary>
            /// Q80 (DBOrderSpec.prg <c>PROPERTY __DBF as DbFileSpec GET oDBF</c>): XsParser does not take a member
            /// line as an entity start when the token behind the entity keyword is no identifier of its token stream: its VS preprocessor
            /// marks the abbreviations (four characters and more) of the standard header's <c>#translate</c> match words as UDC keywords
            /// (<c>__DBF</c> of <c>#translate __DBFIELDS__</c>, dbcmd.xh:23; probe: <c>__DB</c> and <c>__DBF</c> are no entity,
            /// <c>__DBFX</c>, <c>__ABC</c>, <c>_DBF</c> are), so IsStartOfEntity fails and the line is a statement of the member before
            /// it, where the entity keyword opens a block. <paramref name="key"/> is an Entities ExtraInNew of the file that no old
            /// entity starts at, and an old block starts at one of its block tokens with that token's type (the consequence) and also the mechanism, <see cref="HasTranslateWordName"/>: without it the same consequence is
            /// what a new-parser error looks like that takes a statement line inside a body for a member start.
            /// </summary>
            public bool IsReadAsStatement(string key)
            {
                var n = New.Get(key);
                if (n?.Span == null || !IsExtraEntity(key) || Old.Keys.Exists(k => Old.Get(k).Span?.Start == n.Span.Start))
                {
                    return false;
                }
                return n.BlockTokens.Exists(t => OldFile.Blocks.Exists(b => b.Token != null && b.Token.Start == t.Start && b.Token.Type == t.Type))
                    && HasTranslateWordName(n);
            }

            /// <summary>An identifier of a source line (the words <see cref="HasTranslateWordName"/> reads).</summary>
            private static readonly Regex s_word = new Regex("[A-Za-z_][A-Za-z0-9_]*", RegexOptions.CultureInvariant);

            /// <summary>The entity keywords a name can follow (XsParser's IsStartOfEntity looks at the token behind them).</summary>
            private static readonly HashSet<string> s_entityKeywords = new HashSet<string>(StringComparer.OrdinalIgnoreCase)
            {
                "CLASS", "STRUCTURE", "STRUCT", "INTERFACE", "DELEGATE", "ENUM", "EVENT", "PROPERTY", "METHOD", "ACCESS", "ASSIGN",
                "FUNCTION", "FUNC", "PROCEDURE", "PROC", "GLOBAL", "DEFINE", "VOSTRUCT", "UNION", "OPERATOR", "MEMBER",
            };

            /// <summary>
            /// Q80's mechanism: on the entity's first line the token right behind an entity keyword is the entity's name, and that
            /// name has at least four characters and is (or abbreviates) the first match word of a <c>#translate</c> rule of the
            /// standard header (<see cref="XsIdeAdapter.IsStandardHeaderTranslateWord"/>; <c>__DBF</c> of <c>#translate __DBFIELDS__</c>),
            /// which XsParser's VS preprocessor marks as a UDC keyword.
            /// </summary>
            private bool HasTranslateWordName(IdeEntity n)
            {
                if (facts == null || n.Span == null || string.IsNullOrEmpty(n.Name) || n.Name.Length < 4)
                {
                    return false;
                }
                var line = facts.LineText(n.Span.StartLine);
                if (line == null)
                {
                    return false;
                }
                var words = s_word.Matches(line);
                for (int i = 1; i < words.Count; i++)
                {
                    var keyword = words[i - 1];
                    var name = words[i];
                    int gap = keyword.Index + keyword.Length;
                    if (string.Equals(name.Value, n.Name, StringComparison.OrdinalIgnoreCase) && s_entityKeywords.Contains(keyword.Value)
                        && line.Substring(gap, name.Index - gap).Trim().Length == 0)
                    {
                        return XsIdeAdapter.IsStandardHeaderTranslateWord(name.Value, NewFile.Dialect ?? OldFile.Dialect);
                    }
                }
                return false;
            }

            /// <summary>Q80: the old block <paramref name="u"/> starts at a block token of an entity of <see cref="IsReadAsStatement"/>.</summary>
            public bool IsStatementEntityBlock(IdeBlock u)
            {
                if (u?.Token == null || NewFile.Blocks.Exists(b => b.Token != null && b.Token.Start == u.Token.Start))
                {
                    return false;
                }
                return extraEntityKeys.Any(k => IsReadAsStatement(k) && New.Get(k).BlockTokens.Exists(t => t.Start == u.Token.Start && t.Type == u.Token.Type));
            }

            /// <summary>
            /// Q80: the entity after <paramref name="key"/> in new order is an entity of <see cref="IsReadAsStatement"/> that the old end of
            /// <paramref name="key"/> runs over (at or after its start) and the new end does not.
            /// </summary>
            public bool OldEndRunsOverStatementEntity(string key)
            {
                var o = Old.Get(key);
                var n = New.Get(key);
                var nextKey = New.NextKey(key);
                var next = New.Get(nextKey);
                return o?.Span != null && n?.Span != null && next?.Span != null && IsReadAsStatement(nextKey)
                    && o.Span.Stop >= next.Span.Start && n.Span.Stop < next.Span.Start;
            }

            /// <summary>
            /// Q4 behind a local function (R890):<paramref name="key"/> is a type member (not itself a local
            /// function) whose next old entity is one of its LOCAL FUNCTION/PROCEDUREs, and whose old end lies at or after the
            /// start of the parent type's last END block token. XsParser applies the end of the next entity (WithEnd(tokenBefore),
            /// XsParser.prg:250-268) to the member that owns the last local entity, across the END CLASS line, as Q4 does for the
            /// last member itself.
            /// </summary>
            public bool OldEndOverParentEndBehindLocalFunction(string key)
            {
                var m = Old.Get(key);
                var next = Old.Get(Old.NextKey(key));
                if (m?.Span == null || string.IsNullOrEmpty(m.ParentPath) || IsLocalFunctionKind(m.Kind) || next == null || !IsLocalFunctionKind(next.Kind))
                {
                    return false;
                }
                var parent = Old.Get(Old.ParentKey(key));
                var end = parent?.BlockTokens.LastOrDefault(t => t.Type == "END");
                return end != null && m.Span.Stop >= end.Start;
            }

            /// <summary>
            /// Q67 behind the stray END: an END &lt;member&gt; line pops XsParser's type
            /// (<see cref="IsClosedByStrayEnd"/>), so the methods behind it are global entities of the old dump and members of the
            /// type on the new side. The Entities MissingInNew of such an old entity (empty parentPath, start line behind the old end
            /// of a type closed by a stray END) whose ExtraInNew partner has the same kind, name and start and the type's path as
            /// its parentPath, that partner, and the Locals MissingInNew/ExtraInNew of both owners. Before the cascade rule, which
            /// would take the pair (the Missing entity has a new partner at its start).
            /// </summary>
            public bool IsBehindStrayEnd(IdeDiff d, OldFacts facts)
            {
                if ((d.Rule != DiffRule.MissingInNew && d.Rule != DiffRule.ExtraInNew) || missingEntityKeys.Count == 0)
                {
                    return false;
                }
                var key = d.Area == IdeArea.Entities ? d.Key : d.Area == IdeArea.Locals ? IdeLookup.EntityKeyOf(d) : null;
                if (key == null)
                {
                    return false;
                }
                if (strayEndOrphans == null)
                {
                    strayEndOrphans = StrayEndOrphans(facts);
                }
                return strayEndOrphans.Contains(key);
            }

            /// <summary>The keys of the Missing/Extra pairs of <see cref="IsBehindStrayEnd"/> (both sides).</summary>
            private HashSet<string> StrayEndOrphans(OldFacts facts)
            {
                var result = new HashSet<string>(StringComparer.Ordinal);
                var closed = Old.Keys.Select(Old.Get).Where(t => EntityIndex.IsTypeKind(t.Kind) && IsClosedByStrayEnd(t, facts)).ToList();
                if (closed.Count == 0)
                {
                    return result;
                }
                foreach (var m in missingEntityKeys)
                {
                    var o = Old.Get(m);
                    if (o?.Span == null || !string.IsNullOrEmpty(o.ParentPath))
                    {
                        continue;
                    }
                    foreach (var t in closed)
                    {
                        if (t.Span.EndLine >= o.Span.StartLine)
                        {
                            continue;
                        }
                        var path = string.IsNullOrEmpty(t.ParentPath) ? t.Name : t.ParentPath + "/" + t.Name;
                        var partner = New.KeysAt(o.Span.Start).FirstOrDefault(k =>
                        {
                            var n = New.Get(k);
                            return extraEntityKeys.Contains(k) && n.Kind == o.Kind && n.Name == o.Name && n.ParentPath == path;
                        });
                        if (partner != null)
                        {
                            result.Add(m);
                            result.Add(partner);
                            break;
                        }
                    }
                }
                return result;
            }

            /// <summary>
            /// The old range of the entity <paramref name="key"/> is its header: old endLine − startLine is at most the line breaks of
            /// its old SourceCode (the Q14(a) shape of the harness); for a Locals diff (<paramref name="locals"/>) also when the old
            /// owner has no locals (the USING form of Q14a).
            /// </summary>
            public bool OldRangeIsHeader(string key, bool locals)
            {
                var e = Old.Get(key);
                if (e?.Span == null)
                {
                    return false;
                }
                var sourceCode = (e.SourceCode ?? "").Replace("\r\n", "\n");
                bool header = e.Span.EndLine - e.Span.StartLine <= sourceCode.Count(c => c == '\n');
                return header || (locals && (!OldFile.LocalsByEntity.TryGetValue(key, out var l) || l.Count == 0));
            }

            /// <summary>
            /// The new end of the type <paramref name="key"/> is not before the start of its last old child entity (the last old entity
            /// whose parentPath is the type's path or lies below it); true when it has none (the Q5 EOF form).
            /// </summary>
            public bool NewEndNotBeforeLastChild(string key)
            {
                var o = Old.Get(key);
                var n = New.Get(key);
                if (o == null || n?.Span == null)
                {
                    return false;
                }
                var path = string.IsNullOrEmpty(o.ParentPath) ? o.Name ?? "" : o.ParentPath + "/" + o.Name;
                IdeEntity last = null;
                foreach (var k in Old.Keys)
                {
                    var c = Old.Get(k);
                    var parentPath = c.ParentPath ?? "";
                    if (parentPath == path || parentPath.StartsWith(path + "/", StringComparison.Ordinal))
                    {
                        last = c;
                    }
                }
                return last?.Span == null || n.Span.Stop >= last.Span.Start;
            }

            /// <summary>
            /// Q48: <paramref name="key"/> is an Entities MissingInNew diff of an old Field with a parent type whose span start
            /// lies inside the span of a new entity of the same parent that is neither a type nor a field (the member whose
            /// statement XsParser took as a field). The field's source line must also be a statement line of the
            /// adapter (<see cref="IsMemberLineFieldSource"/>).
            /// </summary>
            public bool IsMemberLineField(string key, OldFacts facts)
            {
                if (key == null || !missingEntityKeys.Contains(key))
                {
                    return false;
                }
                var f = Old.Get(key);
                if (f?.Span == null || f.Kind != "Field" || string.IsNullOrEmpty(f.ParentPath) || !IsMemberLineFieldSource(facts.LineText(f.Span.StartLine)))
                {
                    return false;
                }
                return New.Keys.Exists(k =>
                {
                    var m = New.Get(k);
                    return m.Span != null && m.Kind != "Field" && !EntityIndex.IsTypeKind(m.Kind) && m.Kind != "Namespace"
                        && string.Equals(m.ParentPath ?? "", f.ParentPath, StringComparison.Ordinal)
                        && m.Span.Start < f.Span.Start && f.Span.Start <= m.Span.Stop;
                });
            }

            /// <summary>The facts of the file (its source lines, for the mechanism of Q80); null in a context without them.</summary>
            private readonly OldFacts facts;

            /// <summary>The claimed UDC statements of the new side as 0-based (first line, last line) pairs, in line order.</summary>
            private readonly List<(int First, int Last)> claimedStatements = new List<(int First, int Last)>();

            /// <summary>Q115 (<see cref="LocalsPassQuirk"/>): a 0-based new-side line is the first line of a claimed UDC statement, or lies inside one.</summary>
            public bool IsClaimedStatementLine(int line, bool firstLineOnly)
            {
                foreach (var s in claimedStatements)
                {
                    if (line == s.First || (!firstLineOnly && line > s.First && line <= s.Last))
                    {
                        return true;
                    }
                }
                return false;
            }

            public FileContext(IReadOnlyList<IdeDiff> diffs, EntityIndex oldIndex, EntityIndex newIndex, IdeFile oldFile, IdeFile newFile, OldFacts facts = null,
                IReadOnlyList<IdeCommandLine> commandLines = null)
            {
                if (commandLines != null)
                {
                    foreach (var c in commandLines)
                    {
                        if (c.Claimed)
                        {
                            claimedStatements.Add((c.Line, Math.Max(c.Line, c.EndLine)));
                        }
                    }
                }
                Old = oldIndex;
                New = newIndex;
                OldFile = oldFile;
                NewFile = newFile;
                this.facts = facts;
                var missing = new HashSet<string>(StringComparer.Ordinal);
                var extra = new HashSet<string>(StringComparer.Ordinal);
                foreach (var d in diffs)
                {
                    if (d.Area != IdeArea.Entities || d.Key == null || (d.Rule != DiffRule.MissingInNew && d.Rule != DiffRule.ExtraInNew))
                    {
                        continue;
                    }
                    MissingOrExtraEntityKeys.Add(d.Key);
                    if (d.Rule == DiffRule.MissingInNew)
                    {
                        missing.Add(d.Key);
                        missingEntityKeys.Add(d.Key);
                        var e = Old.Get(d.Key);
                        if (e?.Span != null && New.HasOtherKeyAt(e.Span.Start, d.Key))
                        {
                            CascadeMissingKeys.Add(d.Key);
                            PartnerStarts.Add(e.Span.Start);
                        }
                    }
                    else
                    {
                        extra.Add(d.Key);
                        extraEntityKeys.Add(d.Key);
                    }
                }
                PairQuirks(missing, extra);
            }

            /// <summary>Fills <see cref="pairQuirks"/> (see <see cref="PairQuirkOf"/>).</summary>
            private void PairQuirks(HashSet<string> missing, HashSet<string> extra)
            {
                if (missing.Count == 0 || extra.Count == 0)
                {
                    return;
                }
                foreach (var m in missing)
                {
                    var mp = m.Split('|');
                    foreach (var x in extra)
                    {
                        var xp = x.Split('|');
                        if (IsPartialPartSpelling(mp, xp))
                        {
                            pairQuirks[m] = Q41;
                            pairQuirks[x] = Q41;
                            continue;
                        }
                        if (mp.Length == 4 && xp.Length == 4 && mp[0] == xp[0] && mp[1] == xp[1] && mp[2].Length > 0 && mp[2].IndexOf('<') < 0
                            && xp[2].StartsWith(mp[2] + "<", StringComparison.Ordinal) && xp[2].IndexOf(">.", mp[2].Length, StringComparison.Ordinal) > 0)
                        {
                            pairQuirks[m] = Q38;
                            pairQuirks[x] = Q38;
                        }
                    }
                }
            }

            /// <summary>
            /// Q41: the Missing key <paramref name="mp"/> and the Extra key <paramref name="xp"/> (split at '|')
            /// have the same number of segments, their parent segments are equal ignoring case and differ ordinally, every
            /// other segment is ordinally equal, and the old type the Missing parent path names is partial.
            /// </summary>
            private bool IsPartialPartSpelling(string[] mp, string[] xp)
            {
                if (mp.Length != xp.Length || mp.Length < 2 || mp[0].Length == 0
                    || !string.Equals(mp[0], xp[0], StringComparison.OrdinalIgnoreCase) || string.Equals(mp[0], xp[0], StringComparison.Ordinal))
                {
                    return false;
                }
                for (int i = 1; i < mp.Length; i++)
                {
                    if (!string.Equals(mp[i], xp[i], StringComparison.Ordinal))
                    {
                        return false;
                    }
                }
                return Old.IsPartialTypePath(mp[0]);
            }
        }

        /// <summary>The entities of one side by key (counted as <see cref="IdeLookup.Entity"/> counts them), with their parent type.</summary>
        private sealed class EntityIndex
        {
            /// <summary>Kind.IsType (as in OldFacts): the kinds a parentPath segment can name.</summary>
            private static readonly HashSet<string> TypeKinds = new HashSet<string>(StringComparer.Ordinal)
            {
                "Class", "Structure", "Interface", "Delegate", "Enum", "VOStruct", "Union",
            };

            private readonly Dictionary<string, IdeEntity> byKey = new Dictionary<string, IdeEntity>(StringComparer.Ordinal);
            /// <summary>Key → key of the nearest preceding type entity whose own path is the entity's ParentPath.</summary>
            private readonly Dictionary<string, string> parentKey = new Dictionary<string, string>(StringComparer.Ordinal);
            private readonly HashSet<string> typePaths = new HashSet<string>(StringComparer.Ordinal);
            /// <summary>The type paths with at least one entity whose isPartial is set.</summary>
            private readonly HashSet<string> partialTypePaths = new HashSet<string>(StringComparer.Ordinal);
            private readonly Dictionary<int, List<string>> keysByStart = new Dictionary<int, List<string>>();
            private readonly Dictionary<string, int> positionByKey = new Dictionary<string, int>(StringComparer.Ordinal);

            /// <summary>The keys in document order.</summary>
            public readonly List<string> Keys = new List<string>();

            public EntityIndex(IdeFile f)
            {
                var counts = new Dictionary<string, int>(StringComparer.Ordinal);
                var lastTypeByPath = new Dictionary<string, string>(StringComparer.Ordinal);
                foreach (var e in f.Entities)
                {
                    var prefix = (e.ParentPath ?? "") + "|" + (e.Kind ?? "") + "|" + (e.Name ?? "");
                    counts.TryGetValue(prefix, out int occurrence);
                    counts[prefix] = occurrence + 1;
                    var key = IdeKeys.EntityKey(e, occurrence);
                    byKey[key] = e;
                    positionByKey[key] = Keys.Count;
                    Keys.Add(key);

                    var parentPath = e.ParentPath ?? "";
                    if (parentPath.Length > 0 && lastTypeByPath.TryGetValue(parentPath, out var p))
                    {
                        parentKey[key] = p;
                    }
                    if (TypeKinds.Contains(e.Kind ?? ""))
                    {
                        var path = parentPath.Length > 0 ? parentPath + "/" + e.Name : e.Name ?? "";
                        lastTypeByPath[path] = key;
                        typePaths.Add(path);
                        if (e.IsPartial)
                        {
                            partialTypePaths.Add(path);
                        }
                    }
                    if (e.Span != null)
                    {
                        if (!keysByStart.TryGetValue(e.Span.Start, out var list))
                        {
                            keysByStart[e.Span.Start] = list = new List<string>();
                        }
                        list.Add(key);
                    }
                }
            }

            public IdeEntity Get(string key) => key != null && byKey.TryGetValue(key, out var e) ? e : null;

            /// <summary>The key of the entity after <paramref name="key"/> in document order; null for the last one or an unknown key.</summary>
            public string NextKey(string key)
            {
                if (key == null || !positionByKey.TryGetValue(key, out int position) || position + 1 >= Keys.Count)
                {
                    return null;
                }
                return Keys[position + 1];
            }

            /// <summary>The key of the entity before <paramref name="key"/> in document order; null for the first one or an unknown key.</summary>
            public string PreviousKey(string key)
            {
                if (key == null || !positionByKey.TryGetValue(key, out int position) || position == 0)
                {
                    return null;
                }
                return Keys[position - 1];
            }

            /// <summary>Kind.IsType: the kinds a parentPath segment can name.</summary>
            public static bool IsTypeKind(string kind) => TypeKinds.Contains(kind ?? "");

            public string ParentKey(string key) => key != null && parentKey.TryGetValue(key, out var p) ? p : null;

            public bool HasTypePath(string path) => typePaths.Contains(path);

            /// <summary>A type entity with the path <paramref name="path"/> (ParentPath/Name, ordinal) is partial.</summary>
            public bool IsPartialTypePath(string path) => partialTypePaths.Contains(path);

            /// <summary>The keys of the entities whose span starts at <paramref name="start"/>, in document order.</summary>
            public IEnumerable<string> KeysAt(int start)
                => keysByStart.TryGetValue(start, out var list) ? list : Enumerable.Empty<string>();

            public bool HasOtherKeyAt(int start, string key)
                => keysByStart.TryGetValue(start, out var list) && list.Exists(k => !string.Equals(k, key, StringComparison.Ordinal));
        }
    }
}
