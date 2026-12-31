using FluentAssertions;
using RandomizerCore;
using RandomizerCore.Logic;
using RandomizerCore.LogicItems;
using RandomizerCore.LogicItems.Templates;
using RandomizerCore.StringItems;
using RandomizerCore.StringParsing;
#if NET8_0_OR_GREATER
using System.Text.Json;
#endif

namespace RandomizerCoreTests
{
    public class ProgressiveItemTests
    {
        private static (LogicManager Lm, Term[] Counts, Term[] Got, ProgressiveItemGroup Group) CreateLinear(
            string id, params string[] names)
        {
            LogicManagerBuilder lmb = new();
            Term[] counts = names.Select(n => lmb.GetOrAddTerm($"CNT_{n}")).ToArray();
            Term[] got = names.Select(n => lmb.GetOrAddTerm($"GOT_{n}")).ToArray();
            LogicManager lm = new(lmb);
            ProgressiveItemGroup group = ProgressiveItemGroup.CreateLinear(
                id,
                names.Select((n, i) => (n, counts[i], (LogicItem)new SingleItem($"{n}_eff", new TermValue(got[i], 1)))).ToArray());
            return (lm, counts, got, group);
        }

        [Fact]
        public void LinearGroup_GrantsInOrderRegardlessOfCollectedMember()
        {
            var (lm, counts, got, group) = CreateLinear("Linear", "A", "B", "C");
            ProgressiveItem itemA = new("A", group), itemC = new("C", group);
            ProgressionManager pm = new(lm, null);

            pm.Add(itemC);
            got.Select(t => pm.Get(t)).Should().Equal(1, 0, 0);
            pm.Add(itemC);
            got.Select(t => pm.Get(t)).Should().Equal(1, 1, 0);
            // Adding A shifts C1->B and C2->C so C is granted.
            pm.Add(itemA);
            got.Select(t => pm.Get(t)).Should().Equal(1, 1, 1);
            counts.Select(t => pm.Get(t)).Should().Equal(1, 0, 2);
        }

        [Fact]
        public void PartialOrderGroup_RespectsPredecessorsAndMultiplicity()
        {
            LogicManagerBuilder lmb = new();
            Term cA = lmb.GetOrAddTerm("CNT_A"), cB = lmb.GetOrAddTerm("CNT_B"), cC = lmb.GetOrAddTerm("CNT_C");
            Term rA = lmb.GetOrAddTerm("GOT_A"), rB = lmb.GetOrAddTerm("GOT_B"), rC = lmb.GetOrAddTerm("GOT_C");
            ProgressiveItemGroup group = new(
                "DiamondTail",
                ["A", "B", "C"],
                new Dictionary<string, IEnumerable<string>> { ["A"] = [], ["B"] = [], ["C"] = ["A", "B"] },
                new Dictionary<string, Term> { ["A"] = cA, ["B"] = cB, ["C"] = cC },
                new Dictionary<string, LogicItem>
                {
                    ["A"] = new SingleItem("A_eff", new TermValue(rA, 1)),
                    ["B"] = new SingleItem("B_eff", new TermValue(rB, 1)),
                    ["C"] = new SingleItem("C_eff", new TermValue(rC, 1)),
                });

            ProgressionManager pm = new(new LogicManager(lmb), null);
            ProgressiveItem itemB = new("B", group), itemC = new("C", group);
            pm.Add(itemB); // B
            pm.Add(itemC); // A (first missing predecessor)
            pm.Add(itemC); // C
            pm.Add(itemC); // C (multiplicity 2)
            pm.Add(itemB); // B (multiplicity 2)
            new[] { pm.Get(rA), pm.Get(rB), pm.Get(rC) }.Should().Equal(1, 2, 2);
        }

        [Fact]
        public void Exhaustion_WithBoolAndCappedResolvedItems_IsIdempotent()
        {
            LogicManagerBuilder lmb = new();
            Term c1 = lmb.GetOrAddTerm("C1"), c2 = lmb.GetOrAddTerm("C2");
            Term b1 = lmb.GetOrAddTerm("B1"), cap = lmb.GetOrAddTerm("CAP");
            ProgressiveItemGroup group = ProgressiveItemGroup.CreateLinear("Idempotent",
            [
                ("One", c1, new BoolItem("One_eff", b1)),
                ("Two", c2, new CappedItem("Two_eff", [new TermValue(cap, 1)], new TermValue(cap, 2))),
            ]);

            ProgressiveItem itemTwo = new("Two", group);
            ProgressionManager pm = new(new LogicManager(lmb), null);
            for (int i = 0; i < 4; i++) pm.Add(itemTwo);
            new[] { pm.Get(b1), pm.Get(cap), pm.Get(c2) }.Should().Equal(1, 2, 4);
        }

        [Fact]
        public void Validation_RejectsInvalidPartialOrders()
        {
            LogicManagerBuilder lmb = new();
            Term tA = lmb.GetOrAddTerm("TA"), tB = lmb.GetOrAddTerm("TB"), tC = lmb.GetOrAddTerm("TC");
            Term tState = lmb.GetOrAddTerm("STATE", TermType.State);
            EmptyItem e = new("empty");

            void Expect<T>(string[] m, Dictionary<string, IEnumerable<string>> p, Dictionary<string, Term> t, Dictionary<string, LogicItem> i)
                where T : Exception =>
                ((Action)(() => _ = new ProgressiveItemGroup("g", m, p, t, i))).Should().Throw<T>();

            Expect<InvalidOperationException>(["A", "B"], new() { ["A"] = [] }, new() { ["A"] = tA, ["B"] = tB }, new() { ["A"] = e, ["B"] = e });
            Expect<InvalidOperationException>(["A", "B", "C"], new() { ["A"] = [], ["B"] = ["A"], ["C"] = ["B"] }, new() { ["A"] = tA, ["B"] = tB, ["C"] = tC }, new() { ["A"] = e, ["B"] = e, ["C"] = e });
            Expect<InvalidOperationException>(["A"], new() { ["A"] = ["A"] }, new() { ["A"] = tA }, new() { ["A"] = e });
            Expect<InvalidOperationException>(["B", "A"], new() { ["A"] = [], ["B"] = ["A"] }, new() { ["A"] = tA, ["B"] = tB }, new() { ["A"] = e, ["B"] = e });
            Expect<ArgumentException>(["A", "A"], new() { ["A"] = [] }, new() { ["A"] = tA }, new() { ["A"] = e });
            Expect<ArgumentException>(["A"], new() { ["A"] = [] }, new() { ["A"] = tState }, new() { ["A"] = e });
            Expect<ArgumentException>(["A", "B"], new() { ["A"] = [], ["B"] = ["A"] }, new() { ["A"] = tA, ["B"] = tA }, new() { ["A"] = e, ["B"] = e });

            ProgressiveItemGroup valid = ProgressiveItemGroup.CreateLinear("g", [("A", tA, e)]);
            ((Action)(() => _ = new ProgressiveItem("Unknown", valid))).Should().Throw<ArgumentException>();
        }

        [Fact]
        public void GetActualItems_MatchesOverloadsAndSaturates()
        {
            string[] order = ["A", "B", "C"];
            IReadOnlyDictionary<string, IReadOnlyList<string>> preds = new Dictionary<string, IReadOnlyList<string>>
            {
                ["A"] = [], ["B"] = ["A"], ["C"] = ["A", "B"],
            };

            var fromSeq = ProgressiveItemGroup.GetActualItems(["C", "C", "A", "C", "B"], order, preds);
            var fromCounts = ProgressiveItemGroup.GetActualItems(new Dictionary<string, int> { ["A"] = 1, ["B"] = 1, ["C"] = 3 }, order, preds);
            fromSeq.Should().BeEquivalentTo(new Dictionary<string, int> { ["A"] = 1, ["B"] = 1, ["C"] = 3 });
            fromCounts.Should().BeEquivalentTo(fromSeq);

            var saturated = ProgressiveItemGroup.GetActualItems(new Dictionary<string, int> { ["A"] = int.MaxValue, ["C"] = 10 }, order, preds);
            saturated.Should().BeEquivalentTo(new Dictionary<string, int> { ["A"] = int.MaxValue, ["B"] = 1, ["C"] = 9 });
        }

        [Fact]
        public void CloneTempSessionAndMaxedCounter()
        {
            var (lm, counts, got, group) = CreateLinear("Cloak", "Cloak1", "Cloak2");
            ProgressiveItem orig = new("Cloak2", group);
            ProgressiveItem clone = orig with { };
            clone.Should().Be(orig);
            clone.GetHashCode().Should().Be(orig.GetHashCode());

            ProgressionManager pm = new(lm, null);
            pm.StartTemp();
            pm.Add(clone);
            pm.Get(got[0]).Should().Be(1);
            pm.RemoveTempItems();
            new[] { pm.Get(got[0]), pm.Get(counts[1]) }.Should().Equal(0, 0);

            pm.StartTemp();
            pm.Add(orig);
            pm.SaveTempItems();
            new[] { pm.Get(got[0]), pm.Get(counts[1]) }.Should().Equal(1, 1);

            LogicManagerBuilder capLmb = new();
            Term cInt = capLmb.GetOrAddTerm("CNT_INT", TermType.Int);
            ProgressiveItem capItem = new("A", ProgressiveItemGroup.CreateLinear("Cap", [("A", cInt, new EmptyItem("Empty_A"))]));
            ProgressionManager capPm = new(new LogicManager(capLmb), null);
            capItem.TryAddTo(capPm).Should().BeTrue();
            capPm.Set(cInt, int.MaxValue);
            capItem.CheckForEffect(capPm).Should().BeFalse();
            capItem.TryAddTo(capPm).Should().BeFalse();
        }

        [Fact]
        public void RandoItemAndMainUpdater_InteropAndAffectedTerms()
        {
            LogicManagerBuilder lmb = new();
            Term cA = lmb.GetOrAddTerm("CNT_A"), cB = lmb.GetOrAddTerm("CNT_B");
            Term rA = lmb.GetOrAddTerm("GOT_A"), rB = lmb.GetOrAddTerm("GOT_B");
            lmb.AddWaypoint(new RawWaypointDef("HasCloak1", "GOT_A>0", stateless: true));
            lmb.AddWaypoint(new RawWaypointDef("HasCloak2", "GOT_B>0", stateless: true));
            LogicManager lm = new(lmb);

            ProgressiveItemGroup group = ProgressiveItemGroup.CreateLinear("Cloak",
            [
                ("Cloak1", cA, new SingleItem("Cloak1_eff", new TermValue(rA, 1))),
                ("Cloak2", cB, new SingleItem("Cloak2_eff", new TermValue(rB, 1))),
            ]);
            ProgressiveItem prog = new("Cloak2", group);
            prog.GetAffectedTerms().Should().BeEquivalentTo([cB, rA, rB]);

            RandoItem ri = new() { item = prog };
            ri.GetAffectedTerms().Should().BeEquivalentTo([cB, rA, rB]);

            ProgressionManager pm = new(lm, null);
            pm.mu.AddWaypoints(lm.Waypoints);
            pm.mu.StartUpdating();
            pm.Add(ri);
            new[] { pm.Get("HasCloak1"), pm.Get("HasCloak2") }.Should().Equal(1, 0);
            pm.Add(ri);
            pm.Get("HasCloak2").Should().Be(1);
        }

        [Fact]
        public void GroupDictionaries_AreReadOnly()
        {
            var (_, counts, _, group) = CreateLinear("ro", "A");
            ((Action)(() => ((IDictionary<string, IReadOnlyList<string>>)group.OrderedTransitivePredecessors).Add("B", []))).Should().Throw<NotSupportedException>();
            ((Action)(() => ((IDictionary<string, Term>)group.CountTerms).Add("B", counts[0]))).Should().Throw<NotSupportedException>();
            ((Action)(() => ((IDictionary<string, LogicItem>)group.ResolvedItems).Add("B", new EmptyItem("e")))).Should().Throw<NotSupportedException>();
        }

        [Fact]
        public void Template_EqualityNullChecksAndJsonRoundTrip()
        {
            LogicManagerBuilder lmb = new();
            Term c1 = lmb.GetOrAddTerm("CNT_D1"), c2 = lmb.GetOrAddTerm("CNT_D2");
            Term r1 = lmb.GetOrAddTerm("GOT_D1"), r2 = lmb.GetOrAddTerm("GOT_D2");
            lmb.AddItem(new SingleItemTemplate("EFF_D1", ("GOT_D1", 1)));
            lmb.AddItem(new SingleItemTemplate("EFF_D2", ("GOT_D2", 1)));

            ProgressiveItemGroupTemplate gt = new(
                "DashGroup", ["D1", "D2"],
                new() { ["D1"] = [], ["D2"] = ["D1"] },
                new() { ["D1"] = "CNT_D1", ["D2"] = "CNT_D2" },
                new() { ["D1"] = "EFF_D1", ["D2"] = "EFF_D2" });
            ProgressiveItemTemplate tpl = new("D2", gt);
            LogicManager lm = new(lmb);

            ProgressiveItem first = tpl.Create(lm), second = tpl.Create(lm);
            first.Should().Be(second);
            first.GetHashCode().Should().Be(second.GetHashCode());
            first.Group.Should().Be(second.Group);

            ((Action)(() => new ProgressiveItemTemplate("A", null!).Create(lm))).Should().Throw<ArgumentNullException>().WithParameterName("Group");
            ((Action)(() => new ProgressiveItemGroupTemplate("g", null!, new(), new(), new()).Create(lm))).Should().Throw<ArgumentNullException>().WithParameterName("OrderedMembers");
            ((Action)(() => new ProgressiveItemGroupTemplate("g", ["A"], null!, new(), new()).Create(lm))).Should().Throw<ArgumentNullException>().WithParameterName("OrderedTransitivePredecessors");
            ((Action)(() => new ProgressiveItemGroupTemplate("g", ["A"], new(), null!, new()).Create(lm))).Should().Throw<ArgumentNullException>().WithParameterName("CountTerms");
            ((Action)(() => new ProgressiveItemGroupTemplate("g", ["A"], new(), new(), null!).Create(lm))).Should().Throw<ArgumentNullException>().WithParameterName("ResolvedItems");

#if NET8_0_OR_GREATER
            ProgressiveItemTemplate? rt = JsonSerializer.Deserialize<ProgressiveItemTemplate>(JsonSerializer.Serialize(tpl));
            rt.Should().NotBeNull();
            lmb.AddItem(rt!);
            LogicManager rtLm = new(lmb);
            LogicItem d2 = rtLm.GetItemStrict("D2").Should().BeOfType<ProgressiveItem>().Subject;
            ProgressionManager pm = new(rtLm, null);
            pm.Add(d2);
            pm.Add(d2);
            new[] { pm.Get(r1), pm.Get(r2), pm.Get(c1), pm.Get(c2) }.Should().Equal(1, 1, 0, 2);
#endif
        }

        [Fact]
        public void BuildProgressiveItemString_ParsesAndGrantsInOrderThenNoOps()
        {
            LogicManagerBuilder lmb = new();
            Term count = lmb.GetOrAddTerm("PROG_CNT");
            Term g0 = lmb.GetOrAddTerm("GOT_0");
            Term g1 = lmb.GetOrAddTerm("GOT_1");
            Term g2 = lmb.GetOrAddTerm("GOT_2");
            lmb.AddItem(new SingleItem("I0", new TermValue(g0, 1)));
            lmb.AddItem(new SingleItem("I1", new TermValue(g1, 2)));
            lmb.AddItem(new SingleItem("I2", new TermValue(g2, 1)));

            string itemStr = StringItemConversion.BuildProgressiveItemString("PROG_CNT", ["I0", "I1", "I2"]);
            itemStr.Should().Be("`PROG_CNT=0` => *I0 >> `PROG_CNT=1` => *I1 >> `PROG_CNT=2` => *I2 >> PROG_CNT++");
            ItemExpressionUtil.Parse(itemStr).Validate(out _).Should().BeTrue();

            lmb.AddItem(new StringItemTemplate("Prog", itemStr));
            LogicManager lm = new(lmb);
            StringItem prog = lm.GetItemStrict("Prog").Should().BeOfType<StringItem>().Subject;
            ProgressionManager pm = new(lm, null);

            pm.Add(prog);
            new[] { pm.Get(g0), pm.Get(g1), pm.Get(g2), pm.Get(count) }.Should().Equal(1, 0, 0, 1);
            pm.Add(prog);
            new[] { pm.Get(g0), pm.Get(g1), pm.Get(g2), pm.Get(count) }.Should().Equal(1, 2, 0, 2);
            pm.Add(prog);
            new[] { pm.Get(g0), pm.Get(g1), pm.Get(g2), pm.Get(count) }.Should().Equal(1, 2, 1, 3);
            pm.Add(prog);
            new[] { pm.Get(g0), pm.Get(g1), pm.Get(g2), pm.Get(count) }.Should().Equal(1, 2, 1, 4);
            pm.Add(prog);
            new[] { pm.Get(g0), pm.Get(g1), pm.Get(g2), pm.Get(count) }.Should().Equal(1, 2, 1, 5);
        }

        [Fact]
        public void BuildProgressiveItemString_DoesNotFallThroughWhenTierAlreadySatisfied()
        {
            LogicManagerBuilder lmb = new();
            Term count = lmb.GetOrAddTerm("PROG_CNT");
            Term b0 = lmb.GetOrAddTerm("BOOL_0");
            Term g1 = lmb.GetOrAddTerm("GOT_1");
            Term g3 = lmb.GetOrAddTerm("GOT_3");
            EmptyItem empty = new("I2");
            lmb.AddItem(new BoolItem("I0", b0));
            lmb.AddItem(new SingleItem("I1", new TermValue(g1, 1)));
            lmb.AddItem(empty);
            lmb.AddItem(new SingleItem("I3", new TermValue(g3, 1)));

            string itemStr = StringItemConversion.BuildProgressiveItemString("PROG_CNT", ["I0", "I1", "I2", "I3"]);
            lmb.AddItem(new StringItemTemplate("Prog", itemStr));
            LogicManager lm = new(lmb);
            StringItem prog = lm.GetItemStrict("Prog").Should().BeOfType<StringItem>().Subject;
            ProgressionManager pm = new(lm, null);
            pm.Set(b0, 1);

            pm.Add(prog);
            new[] { pm.Get(b0), pm.Get(g1), pm.Get(g3), pm.Get(count) }.Should().Equal(1, 0, 0, 1);
            pm.Add(prog);
            new[] { pm.Get(b0), pm.Get(g1), pm.Get(g3), pm.Get(count) }.Should().Equal(1, 1, 0, 2);
            new ReferenceEffect(empty).AddTo(pm).Should().BeFalse();
            pm.Add(prog);
            new[] { pm.Get(b0), pm.Get(g1), pm.Get(g3), pm.Get(count) }.Should().Equal(1, 1, 0, 3);
            pm.Add(prog);
            new[] { pm.Get(b0), pm.Get(g1), pm.Get(g3), pm.Get(count) }.Should().Equal(1, 1, 1, 4);
        }

        [Fact]
        public void BuildProgressiveItemString_MatchesLinearProgressiveItemGroup()
        {
            LogicManagerBuilder lmb = new();
            Term count = lmb.GetOrAddTerm("CNT");
            Term unused0 = lmb.GetOrAddTerm("UNUSED_0");
            Term unused1 = lmb.GetOrAddTerm("UNUSED_1");
            Term r0 = lmb.GetOrAddTerm("R0");
            Term r1 = lmb.GetOrAddTerm("R1");
            Term r2 = lmb.GetOrAddTerm("R2");
            LogicItem i0 = new BoolItem("I0", r0);
            LogicItem i1 = new CappedItem("I1", [new TermValue(r1, 1)], new TermValue(r1, 1));
            LogicItem i2 = new SingleItem("I2", new TermValue(r2, 2));
            lmb.AddItem(i0);
            lmb.AddItem(i1);
            lmb.AddItem(i2);
            lmb.AddItem(new StringItemTemplate("ProgStr", StringItemConversion.BuildProgressiveItemString("CNT", ["I0", "I1", "I2"])));
            LogicManager lm = new(lmb);

            ProgressiveItemGroup group = ProgressiveItemGroup.CreateLinear("Linear",
            [
                ("T0", unused0, i0),
                ("T1", unused1, i1),
                ("T2", count, i2),
            ]);
            ProgressiveItem progItem = new("T2", group);
            StringItem progStr = lm.GetItemStrict("ProgStr").Should().BeOfType<StringItem>().Subject;

            ProgressionManager pmGroup = new(lm, null);
            ProgressionManager pmStr = new(lm, null);
            for (int step = 0; step < 3; step++)
            {
                pmGroup.Add(progItem);
                pmStr.Add(progStr);
                new[] { pmStr.Get(r0), pmStr.Get(r1), pmStr.Get(r2), pmStr.Get(count) }
                    .Should().Equal(pmGroup.Get(r0), pmGroup.Get(r1), pmGroup.Get(r2), pmGroup.Get(count));
            }
            // Past the last tier, ProgressiveItemGroup repeats I2 while the T=i StringItem only increments CNT.
            pmGroup.Add(progItem);
            pmStr.Add(progStr);
            new[] { pmGroup.Get(r0), pmGroup.Get(r1), pmGroup.Get(r2), pmGroup.Get(count) }.Should().Equal(1, 1, 4, 4);
            new[] { pmStr.Get(r0), pmStr.Get(r1), pmStr.Get(r2), pmStr.Get(count) }.Should().Equal(1, 1, 2, 4);
        }

        [Fact]
        public void BuildProgressiveItemString_ValidatesArguments()
        {
            ((Action)(() => StringItemConversion.BuildProgressiveItemString(null!, ["I0"]))).Should().Throw<ArgumentException>().WithParameterName("countTermName");
            ((Action)(() => StringItemConversion.BuildProgressiveItemString("", ["I0"]))).Should().Throw<ArgumentException>().WithParameterName("countTermName");
            ((Action)(() => StringItemConversion.BuildProgressiveItemString("   ", ["I0"]))).Should().Throw<ArgumentException>().WithParameterName("countTermName");
            ((Action)(() => StringItemConversion.BuildProgressiveItemString("T", null!))).Should().Throw<ArgumentNullException>().WithParameterName("itemNames");
            ((Action)(() => StringItemConversion.BuildProgressiveItemString("T", []))).Should().Throw<ArgumentException>().WithParameterName("itemNames");
            ((Action)(() => StringItemConversion.BuildProgressiveItemString("T", ["I0", null!]))).Should().Throw<ArgumentException>().WithParameterName("itemNames");
            ((Action)(() => StringItemConversion.BuildProgressiveItemString("T", ["I0", ""]))).Should().Throw<ArgumentException>().WithParameterName("itemNames");
            ((Action)(() => StringItemConversion.BuildProgressiveItemString("T", ["I0", "   "]))).Should().Throw<ArgumentException>().WithParameterName("itemNames");
        }
    }
}
