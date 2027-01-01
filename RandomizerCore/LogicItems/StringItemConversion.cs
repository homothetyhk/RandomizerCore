using RandomizerCore.Logic;
using RandomizerCore.StringItems;
using RandomizerCore.StringParsing;

namespace RandomizerCore.LogicItems
{
    public static class StringItemConversion
    {
        private static readonly ExpressionBuilder<ItemExpressionType> eb = new(new ItemOperatorProvider(), new ItemExpressionFactory());


        public static bool TryConvertToItemString(LogicItem item, out string itemString)
        {
            bool result = TryConvertToItemExpression(item, out Expression<ItemExpressionType> expr);
            itemString = result ? expr.Print() : null;
            return result;
        }

        public static Expression<ItemExpressionType> Convert(SingleItem item) => item.Effect.Value == 1
                ? eb.ApplyPostfixOperator(eb.NameAtom(item.Effect.Term.Name), eb.Op(ItemOperatorProvider.Increment))
                : eb.ApplyInfixOperator(eb.NameAtom(item.Effect.Term.Name), eb.Op(ItemOperatorProvider.AdditionAssignment), eb.NumberAtom(item.Effect.Value));

        public static Expression<ItemExpressionType> Convert(MultiItem item) => item.Effects.Select(e => Convert(new SingleItem(item.Name, e)))
                .Aggregate((iL, iR) => eb.ApplyInfixOperator(iL, eb.Op(ItemOperatorProvider.Chaining), iR));

        public static Expression<ItemExpressionType> Convert(EmptyItem item) => eb.NameAtom(ItemExpressionFactory.EmptyEffect);

        public static Expression<ItemExpressionType> Convert(BoolItem item) => eb.ApplyInfixOperator(eb.NameAtom(item.Term.Name), eb.Op(ItemOperatorProvider.MaxAssignment), eb.NumberAtom(1));

        public static Expression<ItemExpressionType> Convert(CappedItem item) => eb.ApplyInfixOperator(
            eb.StringAtom($"{item.Cap.Term.Name}<{item.Cap.Value}"),
            eb.Op(ItemOperatorProvider.Conditional),
            Convert(new MultiItem(item.Name, item.Effects)));

        public static Expression<ItemExpressionType> Convert(BranchedItem item)
        {
            bool t = TryConvertToItemExpression(item.TrueItem, out Expression<ItemExpressionType> exprT);
            bool f = TryConvertToItemExpression(item.FalseItem, out Expression<ItemExpressionType> exprF);
            Expression<ItemExpressionType> logic = eb.StringAtom(item.Logic.InfixSource);
            OperatorToken op = eb.Op(ItemOperatorProvider.Conditional);

            if (t && !f)
            {
                return eb.ApplyInfixOperator(logic, op, exprT);
            }
            else if (!t && f)
            {
                return eb.ApplyInfixOperator(eb.ApplyPrefixOperator(eb.Op(ItemOperatorProvider.Negation), logic), op, exprF);
            }
            else if (t && f)
            {
                return eb.ApplyInfixOperator(
                    eb.ApplyInfixOperator(logic, op, exprT),
                    eb.Op(ItemOperatorProvider.Chaining),
                    eb.ApplyInfixOperator(eb.ApplyPrefixOperator(eb.Op(ItemOperatorProvider.Negation), logic), op, exprF)
                    );
            }
            else
            {
                return eb.ApplyInfixOperator(logic, op, eb.NameAtom(ItemExpressionFactory.EmptyEffect));
            }
        }

        public static string BuildProgressiveItemString(string countTermName, IReadOnlyList<string> itemNames) =>
            BuildProgressiveItemExpression(countTermName, itemNames).Print();

        public static Expression<ItemExpressionType> BuildProgressiveItemExpression(string countTermName, IReadOnlyList<string> itemNames)
        {
            if (string.IsNullOrWhiteSpace(countTermName))
                throw new ArgumentException("Count term name must be non-empty.", nameof(countTermName));
            if (itemNames is null)
                throw new ArgumentNullException(nameof(itemNames));
            if (itemNames.Count == 0)
                throw new ArgumentException("Item names must contain at least one entry.", nameof(itemNames));

            OperatorToken conditional = eb.Op(ItemOperatorProvider.Conditional);
            OperatorToken reference = eb.Op(ItemOperatorProvider.Reference);
            List<Expression<ItemExpressionType>> parts = new(itemNames.Count + 1);
            for (int i = 0; i < itemNames.Count; i++)
            {
                string itemName = itemNames[i];
                if (string.IsNullOrWhiteSpace(itemName))
                    throw new ArgumentException($"Item name at index {i} must be non-empty.", nameof(itemNames));

                parts.Add(eb.ApplyInfixOperator(
                    eb.StringAtom($"{countTermName}={i}"),
                    conditional,
                    eb.ApplyPrefixOperator(reference, eb.NameAtom(itemName))));
            }
            parts.Add(eb.ApplyPostfixOperator(eb.NameAtom(countTermName), eb.Op(ItemOperatorProvider.Increment)));
            return eb.ApplyInfixOperatorLeftAssoc(parts, eb.Op(ItemOperatorProvider.Chaining));
        }

        public static bool TryConvertToItemExpression(LogicItem item, out Expression<ItemExpressionType> expr)
        {
            switch (item)
            {
                case SingleItem si:
                    expr = Convert(si);
                    return true;
                case MultiItem mi:
                    expr = Convert(mi);
                    return true;
                case EmptyItem ei:
                    expr = Convert(ei);
                    return true;
                case BoolItem bi:
                    expr = Convert(bi);
                    return true;
                case CappedItem ci:
                    expr = Convert(ci);
                    return true;
                case BranchedItem bi:
                    expr = Convert(bi);
                    return true;
                case null:
                default:
                    expr = default;
                    return false;
            }
        }
    }
}
