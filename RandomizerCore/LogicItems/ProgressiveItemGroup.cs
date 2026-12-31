using System.Collections.ObjectModel;
using RandomizerCore.Logic;

namespace RandomizerCore.LogicItems
{
    public sealed class ProgressiveItemGroup : IEquatable<ProgressiveItemGroup>
    {
        private readonly HashSet<string> _members;

        public string GroupId { get; }
        public IReadOnlyList<string> OrderedMembers { get; }
        public IReadOnlyDictionary<string, IReadOnlyList<string>> OrderedTransitivePredecessors { get; }
        public IReadOnlyDictionary<string, Term> CountTerms { get; }
        public IReadOnlyDictionary<string, LogicItem> ResolvedItems { get; }

        public ProgressiveItemGroup(
            string groupId,
            IEnumerable<string> orderedMembers,
            IReadOnlyDictionary<string, IEnumerable<string>> orderedTransitivePredecessors,
            IReadOnlyDictionary<string, Term> countTerms,
            IReadOnlyDictionary<string, LogicItem> resolvedItems)
        {
            if (string.IsNullOrEmpty(groupId)) throw new ArgumentException("GroupId must be non-empty.", nameof(groupId));
            if (orderedMembers is null) throw new ArgumentNullException(nameof(orderedMembers));
            if (orderedTransitivePredecessors is null) throw new ArgumentNullException(nameof(orderedTransitivePredecessors));
            if (countTerms is null) throw new ArgumentNullException(nameof(countTerms));
            if (resolvedItems is null) throw new ArgumentNullException(nameof(resolvedItems));

            GroupId = groupId;
            string[] members = orderedMembers.ToArray();
            if (members.Length == 0) throw new ArgumentException("OrderedMembers must contain at least one member.", nameof(orderedMembers));

            _members = new HashSet<string>();
            for (int i = 0; i < members.Length; i++)
            {
                string member = members[i] ?? throw new ArgumentException("OrderedMembers cannot contain null.", nameof(orderedMembers));
                if (!_members.Add(member)) throw new ArgumentException($"Duplicate member '{member}' in progressive group '{GroupId}'.", nameof(orderedMembers));
            }
            OrderedMembers = Array.AsReadOnly(members);

            Dictionary<string, IReadOnlyList<string>> predCopy = new(orderedTransitivePredecessors.Count);
            foreach (var kvp in orderedTransitivePredecessors)
                predCopy[kvp.Key] = Array.AsReadOnly((kvp.Value ?? throw new ArgumentException($"Predecessor list for '{kvp.Key}' is null.", nameof(orderedTransitivePredecessors))).ToArray());
            OrderedTransitivePredecessors = new ReadOnlyDictionary<string, IReadOnlyList<string>>(predCopy);

            Dictionary<string, Term> termCopy = new(countTerms.Count);
            HashSet<Term> seenCountTerms = new();
            foreach (var kvp in countTerms)
            {
                if (kvp.Value is null) throw new ArgumentException($"Count term for '{kvp.Key}' is null.", nameof(countTerms));
                if (kvp.Value.Type == TermType.State) throw new ArgumentException($"Count term '{kvp.Value.Name}' for '{kvp.Key}' cannot be a State term.", nameof(countTerms));
                if (!seenCountTerms.Add(kvp.Value)) throw new ArgumentException($"Duplicate count term '{kvp.Value.Name}' for '{kvp.Key}' in progressive group '{GroupId}'.", nameof(countTerms));
                termCopy[kvp.Key] = kvp.Value;
            }
            CountTerms = new ReadOnlyDictionary<string, Term>(termCopy);

            Dictionary<string, LogicItem> itemCopy = new(resolvedItems.Count);
            foreach (var kvp in resolvedItems)
                itemCopy[kvp.Key] = kvp.Value ?? throw new ArgumentException($"Resolved item for '{kvp.Key}' is null.", nameof(resolvedItems));
            ResolvedItems = new ReadOnlyDictionary<string, LogicItem>(itemCopy);

            ValidateCompletelyDefined();
            ValidateTransitive();
            ValidateIrreflexive();
            ValidateOrderConsistency();
        }

        public static ProgressiveItemGroup CreateLinear(string groupId, IReadOnlyList<(string Name, Term CountTerm, LogicItem Item)> members)
        {
            if (members is null) throw new ArgumentNullException(nameof(members));
            List<string> ordered = new(members.Count);
            Dictionary<string, IEnumerable<string>> preds = new(members.Count);
            Dictionary<string, Term> terms = new(members.Count);
            Dictionary<string, LogicItem> items = new(members.Count);
            foreach (var (name, countTerm, item) in members)
            {
                preds[name] = ordered.ToArray();
                ordered.Add(name);
                terms[name] = countTerm;
                items[name] = item;
            }
            return new ProgressiveItemGroup(groupId, ordered, preds, terms, items);
        }

        public bool ContainsMember(string memberName) => memberName is not null && _members.Contains(memberName);

        public bool Equals(ProgressiveItemGroup? other)
        {
            if (ReferenceEquals(this, other)) return true;
            if (other is null || !string.Equals(GroupId, other.GroupId, StringComparison.Ordinal) || OrderedMembers.Count != other.OrderedMembers.Count)
                return false;
            for (int i = 0; i < OrderedMembers.Count; i++)
            {
                string m = OrderedMembers[i];
                if (!string.Equals(m, other.OrderedMembers[i], StringComparison.Ordinal)
                    || !Equals(CountTerms[m], other.CountTerms[m])
                    || !Equals(ResolvedItems[m], other.ResolvedItems[m])
                    || !OrderedTransitivePredecessors[m].SequenceEqual(other.OrderedTransitivePredecessors[m], StringComparer.Ordinal))
                    return false;
            }
            return true;
        }

        public override bool Equals(object? obj) => obj is ProgressiveItemGroup other && Equals(other);

        public override int GetHashCode()
        {
            unchecked
            {
                int hash = (17 * 31) + StringComparer.Ordinal.GetHashCode(GroupId);
                for (int i = 0; i < OrderedMembers.Count; i++)
                {
                    string m = OrderedMembers[i];
                    hash = (hash * 31) + StringComparer.Ordinal.GetHashCode(m);
                    hash = (hash * 31) + CountTerms[m].GetHashCode();
                    hash = (hash * 31) + ResolvedItems[m].GetHashCode();
                    foreach (string p in OrderedTransitivePredecessors[m])
                        hash = (hash * 31) + StringComparer.Ordinal.GetHashCode(p);
                }
                return hash;
            }
        }

        public static Dictionary<string, int> GetActualItems(
            IEnumerable<string> collectedItems,
            IReadOnlyList<string> orderedMembers,
            IReadOnlyDictionary<string, IReadOnlyList<string>> orderedTransitivePredecessors)
        {
            if (collectedItems is null) throw new ArgumentNullException(nameof(collectedItems));
            if (orderedMembers is null) throw new ArgumentNullException(nameof(orderedMembers));
            if (orderedTransitivePredecessors is null) throw new ArgumentNullException(nameof(orderedTransitivePredecessors));

            Dictionary<string, long> counts = new();
            foreach (string item in collectedItems)
                counts[item] = counts.TryGetValue(item, out long existing) ? existing + 1L : 1L;
            return ToIntDictionary(ComputeActualItems(counts, orderedMembers, orderedTransitivePredecessors));
        }

        public static Dictionary<string, int> GetActualItems(
            IReadOnlyDictionary<string, int> collectedCounts,
            IReadOnlyList<string> orderedMembers,
            IReadOnlyDictionary<string, IReadOnlyList<string>> orderedTransitivePredecessors)
        {
            if (collectedCounts is null) throw new ArgumentNullException(nameof(collectedCounts));
            if (orderedMembers is null) throw new ArgumentNullException(nameof(orderedMembers));
            if (orderedTransitivePredecessors is null) throw new ArgumentNullException(nameof(orderedTransitivePredecessors));

            Dictionary<string, long> counts = new(collectedCounts.Count);
            foreach (var kvp in collectedCounts)
                if (kvp.Value > 0) counts[kvp.Key] = kvp.Value;
            return ToIntDictionary(ComputeActualItems(counts, orderedMembers, orderedTransitivePredecessors));
        }

        public string ResolveNextMember(string collectedMemberName, ProgressionManager pm)
        {
            if (pm is null) throw new ArgumentNullException(nameof(pm));
            if (!ContainsMember(collectedMemberName)) throw UnexpectedMember(collectedMemberName);

            Dictionary<string, long> counts = new(OrderedMembers.Count);
            foreach (string m in OrderedMembers) counts[m] = pm.Get(CountTerms[m]);

            Dictionary<string, long> prev = ComputeActualItems(counts, OrderedMembers, OrderedTransitivePredecessors);
            counts[collectedMemberName] += 1L;
            Dictionary<string, long> next = ComputeActualItems(counts, OrderedMembers, OrderedTransitivePredecessors);

            foreach (var kvp in next)
            {
                if (kvp.Value > (prev.TryGetValue(kvp.Key, out long v) ? v : 0L)) return kvp.Key;
            }
            throw new InvalidOperationException($"Failed to resolve next progressive item for '{collectedMemberName}' in group '{GroupId}'.");
        }

        public LogicItem ResolveNextItem(string collectedMemberName, ProgressionManager pm) =>
            ResolvedItems[ResolveNextMember(collectedMemberName, pm)];

        public IEnumerable<Term> GetAffectedTerms() =>
            CountTerms.Values.Concat(ResolvedItems.Values.SelectMany(i => i.GetAffectedTerms())).Distinct();

        public IEnumerable<Term> GetAffectedTerms(string collectedMemberName)
        {
            if (!ContainsMember(collectedMemberName)) throw UnexpectedMember(collectedMemberName);
            return new[] { CountTerms[collectedMemberName] }
                .Concat(ResolvedItems.Values.SelectMany(i => i.GetAffectedTerms()))
                .Distinct();
        }

        private static Dictionary<string, long> ComputeActualItems(
            IReadOnlyDictionary<string, long> collectedCounts,
            IReadOnlyList<string> orderedMembers,
            IReadOnlyDictionary<string, IReadOnlyList<string>> orderedTransitivePredecessors)
        {
            Dictionary<string, long> result = new();
            for (int i = 0; i < orderedMembers.Count; i++)
            {
                string item = orderedMembers[i];
                if (!collectedCounts.TryGetValue(item, out long remaining) || remaining <= 0L) continue;

                IReadOnlyList<string> preds = orderedTransitivePredecessors[item];
                for (int pIdx = 0; pIdx < preds.Count && remaining > 0L; pIdx++)
                {
                    if (!result.ContainsKey(preds[pIdx]))
                    {
                        result.Add(preds[pIdx], 1L);
                        remaining--;
                    }
                }
                if (remaining > 0L)
                    result[item] = result.TryGetValue(item, out long value) ? value + remaining : remaining;
            }
            return result;
        }

        private static Dictionary<string, int> ToIntDictionary(Dictionary<string, long> source) =>
            source.ToDictionary(kvp => kvp.Key, kvp => kvp.Value > int.MaxValue ? int.MaxValue : (int)kvp.Value);

        private void ValidateCompletelyDefined()
        {
            foreach (string s in OrderedMembers)
            {
                if (!OrderedTransitivePredecessors.ContainsKey(s)) throw IncompletelyDefinedItem(s);
                if (!CountTerms.ContainsKey(s)) throw new InvalidOperationException($"Item '{s}' in progressive group '{GroupId}' is missing a count term.");
                if (!ResolvedItems.ContainsKey(s)) throw new InvalidOperationException($"Item '{s}' in progressive group '{GroupId}' is missing a resolved item.");
            }
            if (OrderedMembers.Count != OrderedTransitivePredecessors.Count)
                throw IncompletelyDefinedItem(OrderedTransitivePredecessors.Keys.Except(OrderedMembers).First());
            if (OrderedMembers.Count != CountTerms.Count)
                throw new InvalidOperationException($"Count term defined for undeclared member '{CountTerms.Keys.Except(OrderedMembers).First()}' in progressive group '{GroupId}'.");
            if (OrderedMembers.Count != ResolvedItems.Count)
                throw new InvalidOperationException($"Resolved item defined for undeclared member '{ResolvedItems.Keys.Except(OrderedMembers).First()}' in progressive group '{GroupId}'.");
            foreach (string p in OrderedTransitivePredecessors.Values.SelectMany(l => l))
                if (!OrderedTransitivePredecessors.ContainsKey(p)) throw IncompletelyDefinedItem(p);
        }

        private void ValidateTransitive()
        {
            foreach (var kvp in OrderedTransitivePredecessors)
                foreach (string p in kvp.Value)
                {
                    string? missing = OrderedTransitivePredecessors[p].Except(kvp.Value).FirstOrDefault();
                    if (missing is not null)
                        throw new InvalidOperationException($"Member '{kvp.Key}' in progressive group '{GroupId}' is missing transitive predecessor '{missing}' of '{p}'.");
                }
        }

        private void ValidateIrreflexive()
        {
            foreach (var kvp in OrderedTransitivePredecessors)
                if (kvp.Value.Contains(kvp.Key))
                    throw new InvalidOperationException($"Member '{kvp.Key}' in progressive group '{GroupId}' declares itself as a predecessor.");
        }

        private void ValidateOrderConsistency()
        {
            HashSet<string> allowed = new(OrderedMembers);
            for (int i = OrderedMembers.Count - 2; i >= 0; i--)
            {
                allowed.Remove(OrderedMembers[i + 1]);
                string current = OrderedMembers[i];
                string? missing = OrderedTransitivePredecessors[current].Except(allowed).FirstOrDefault();
                if (missing is not null)
                    throw new InvalidOperationException($"'{missing}' is declared as a predecessor of '{current}', but occurs after '{current}' in OrderedMembers for progressive group '{GroupId}'.");
            }
        }

        private InvalidOperationException IncompletelyDefinedItem(string name) =>
            new($"Item '{name}' appears in data of progressive group '{GroupId}', but is not both an entry of OrderedMembers and a key of OrderedTransitivePredecessors.");

        private InvalidOperationException UnexpectedMember(string name) =>
            new($"Item '{name}' was not declared in progressive group '{GroupId}'.");
    }
}
