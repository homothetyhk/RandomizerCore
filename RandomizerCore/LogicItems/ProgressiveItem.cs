using RandomizerCore.Logic;

namespace RandomizerCore.LogicItems
{
    public sealed record ProgressiveItem : LogicItem, IConditionalItem
    {
        public ProgressiveItemGroup Group { get; init; }

        public ProgressiveItem(string Name, ProgressiveItemGroup Group) : base(Name)
        {
            if (Group is null) throw new ArgumentNullException(nameof(Group));
            if (!Group.ContainsMember(Name))
            {
                throw new ArgumentException($"Member '{Name}' is not declared in progressive group '{Group.GroupId}'.", nameof(Name));
            }
            this.Group = Group;
        }

        public override void AddTo(ProgressionManager pm)
        {
            LogicItem resolved = Group.ResolveNextItem(Name, pm);
            pm.Incr(Group.CountTerms[Name], 1);
            resolved.AddTo(pm);
        }

        public override IEnumerable<Term> GetAffectedTerms() => Group.GetAffectedTerms(Name);

        public bool CheckForEffect(ProgressionManager pm)
        {
            Term countTerm = Group.CountTerms[Name];
            int current = pm.Get(countTerm);
            int max = countTerm.Type == TermType.Int ? int.MaxValue : sbyte.MaxValue;
            if (current < max)
            {
                return true;
            }

            LogicItem resolved = Group.ResolveNextItem(Name, pm);
            return resolved is not IConditionalItem icl || icl.CheckForEffect(pm);
        }

        public bool TryAddTo(ProgressionManager pm)
        {
            if (!CheckForEffect(pm))
            {
                return false;
            }

            AddTo(pm);
            return true;
        }
    }
}
