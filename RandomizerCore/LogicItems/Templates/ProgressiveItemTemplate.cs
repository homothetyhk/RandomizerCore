using RandomizerCore.Logic;

namespace RandomizerCore.LogicItems.Templates
{
    public record ProgressiveItemGroupTemplate(
        string GroupId,
        string[] OrderedMembers,
        Dictionary<string, string[]> OrderedTransitivePredecessors,
        Dictionary<string, string> CountTerms,
        Dictionary<string, string> ResolvedItems)
    {
        public ProgressiveItemGroup Create(LogicManager lm)
        {
            if (lm is null) throw new ArgumentNullException(nameof(lm));
            if (string.IsNullOrEmpty(GroupId)) throw new ArgumentException("GroupId must be non-empty.", nameof(GroupId));
            if (OrderedMembers is null) throw new ArgumentNullException(nameof(OrderedMembers));
            if (OrderedTransitivePredecessors is null) throw new ArgumentNullException(nameof(OrderedTransitivePredecessors));
            if (CountTerms is null) throw new ArgumentNullException(nameof(CountTerms));
            if (ResolvedItems is null) throw new ArgumentNullException(nameof(ResolvedItems));

            Dictionary<string, IEnumerable<string>> preds = OrderedTransitivePredecessors.ToDictionary(kvp => kvp.Key, kvp => (IEnumerable<string>)kvp.Value);
            Dictionary<string, Term> terms = CountTerms.ToDictionary(kvp => kvp.Key, kvp => lm.GetTermStrict(kvp.Value));
            Dictionary<string, LogicItem> items = ResolvedItems.ToDictionary(kvp => kvp.Key, kvp => lm.GetItemStrict(kvp.Value));

            return new ProgressiveItemGroup(GroupId, OrderedMembers, preds, terms, items);
        }
    }

    public record ProgressiveItemTemplate(string Name, ProgressiveItemGroupTemplate Group) : LogicItemTemplate<ProgressiveItem>(Name)
    {
        public override ProgressiveItem Create(LogicManager lm)
        {
            if (lm is null) throw new ArgumentNullException(nameof(lm));
            if (Group is null) throw new ArgumentNullException(nameof(Group));
            return new ProgressiveItem(Name, Group.Create(lm));
        }
    }
}
