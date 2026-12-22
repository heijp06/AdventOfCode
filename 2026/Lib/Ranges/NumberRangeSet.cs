using Lib.Graphs;
using System.Collections;

namespace Lib.Ranges;

/// <summary>
/// Represents a set of ranges.
/// </summary>
public abstract class NumberRangeSet : IEnumerable<NumberRange>
{
    private class EmptyRangeSet : NumberRangeSet
    {
        public override long Height => 0;
        public override NumberRangeSet Add(NumberRange range) =>
            range == NumberRange.Empty ? Empty : RangeSetNode.Create(Empty, range, Empty);
        protected override long FindStartOfRangeContaining(long start) => start;
        protected override long FindEndOfRangeContaining(long end) => end;
        public override NumberRangeSet RemoveSmallerOrEqual(long number) => Empty;
        public override NumberRangeSet RemoveGreaterOrEqual(long number) => Empty;
        public override (NumberRangeSet left, NumberRangeSet right) SplitBefore(long number) => (Empty, Empty);
        public override NumberRangeSet ApplyOffset(long offset) => Empty;
        public override NumberRangeSet Negate() => Empty;
        public override NumberRange First() => NumberRange.Empty;
        public override NumberRange Last() => NumberRange.Empty;
        public override NumberRangeSet Append(NumberRangeSet rangeSet) => rangeSet;
        public override NumberRangeSet Remove(NumberRange range) => Empty;
        public override IEnumerator<NumberRange> GetEnumerator() { yield break; }
        public override string ToString() => "[]";
        public override void BuildDot(DotBuilder builder) => builder.AddNode(this, ToString());
        public override NumberRangeSet NormalizeRoot() => Empty;
    }

    private class OffsetRangeSet : NumberRangeSet
    {
        private static readonly Dictionary<(long, NumberRangeSet), NumberRangeSet> _created = [];
        public static NumberRangeSet Create(long offset, NumberRangeSet inner)
        {
            if (_created.TryGetValue((offset, inner), out var rangeSet))
                return rangeSet;
            rangeSet = inner switch
            {
                EmptyRangeSet => Empty,
                _ when offset == 0 => inner,
                OffsetRangeSet innerOffset => Create(offset + innerOffset.Offset, innerOffset.Inner),
                NegateRangeSet innerNegate when innerNegate.Inner is OffsetRangeSet innerInnerOffset =>
                    Create(offset - innerInnerOffset.Offset, NegateRangeSet.Create(innerInnerOffset.Inner)),
                RangeSetNode innerRangeSet when innerRangeSet.Left == Empty =>
                    RangeSetNode.Create(Empty, innerRangeSet.Range.ApplyOffset(offset), Create(offset, innerRangeSet.Right)),
                RangeSetNode innerRangeSet when innerRangeSet.Right == Empty =>
                    RangeSetNode.Create(Create(offset, innerRangeSet.Left), innerRangeSet.Range.ApplyOffset(offset), Empty),
                _ => new OffsetRangeSet(offset, inner)
            };
            _created[(offset, inner)] = rangeSet;
            return rangeSet;
        }

        private OffsetRangeSet(long offset, NumberRangeSet inner)
        {
            Offset = offset;
            Inner = inner;
        }
        public long Offset { get; }
        public NumberRangeSet Inner { get; }
        public override long Height => Inner.Height;
        public override NumberRangeSet Add(NumberRange range) =>
            Create(Offset, Inner.Add(range.ApplyOffset(-Offset)));
        protected override long FindStartOfRangeContaining(long start) =>
            Inner.FindStartOfRangeContaining(start - Offset) + Offset;
        protected override long FindEndOfRangeContaining(long end) =>
            Inner.FindEndOfRangeContaining(end - Offset) + Offset;
        public override NumberRangeSet RemoveSmallerOrEqual(long number) =>
            Create(Offset, Inner.RemoveSmallerOrEqual(number - Offset));
        public override NumberRangeSet RemoveGreaterOrEqual(long number) =>
            Create(Offset, Inner.RemoveGreaterOrEqual(number - Offset));
        public override (NumberRangeSet left, NumberRangeSet right) SplitBefore(long number)
        {
            var (left, right) = Inner.SplitBefore(number - Offset);
            return (Create(Offset, left), Create(Offset, right));
        }
        public override NumberRangeSet ApplyOffset(long offset) => Create(offset + Offset, Inner);
        public override NumberRangeSet Negate() => Create(-Offset, NegateRangeSet.Create(Inner));
        public override NumberRange First() => Inner.First().ApplyOffset(Offset);
        public override NumberRange Last() => Inner.Last().ApplyOffset(Offset);
        public override NumberRangeSet Append(NumberRangeSet rangeSet) =>
            Create(Offset, Inner.Append(rangeSet.ApplyOffset(-Offset)));
        public override NumberRangeSet Remove(NumberRange range) =>
            Create(Offset, Inner.Remove(range.ApplyOffset(-Offset)));
        public override IEnumerator<NumberRange> GetEnumerator()
        {
            foreach (var range in Inner)
                yield return range.ApplyOffset(Offset);
        }
        public override void BuildDot(DotBuilder builder)
        {
            builder
                .AddNode(this, ToString())
                .AddEdge(this, Inner);
            Inner.BuildDot(builder);
        }
        public override string ToString() => Offset < 0 ? Offset.ToString() : "+" + Offset;
        public override NumberRangeSet NormalizeRoot()
        {
            var normalized = Inner.NormalizeRoot();
            return normalized is RangeSetNode root
                ? RangeSetNode.Create(
                    Create(Offset, root.Left), root.Range.ApplyOffset(Offset), Create(Offset, root.Right))
                : Create(Offset, normalized);
        }
    }

    private class NegateRangeSet : NumberRangeSet
    {
        private static readonly Dictionary<NumberRangeSet, NumberRangeSet> _created = [];
        public static NumberRangeSet Create(NumberRangeSet inner)
        {
            if (_created.TryGetValue(inner, out var rangeSet))
                return rangeSet;
            rangeSet = inner switch
            {
                EmptyRangeSet => Empty,
                NegateRangeSet innerNegate => innerNegate.Inner,
                OffsetRangeSet innerOffset when innerOffset.Inner is NegateRangeSet innerInnerNegate =>
                    OffsetRangeSet.Create(-innerOffset.Offset, innerInnerNegate.Inner),
                RangeSetNode innerRangeSet when innerRangeSet.Left == Empty =>
                    RangeSetNode.Create(Create(innerRangeSet.Right), innerRangeSet.Range.Negate(), Empty),
                RangeSetNode innerRangeSet when innerRangeSet.Right == Empty =>
                    RangeSetNode.Create(Empty, innerRangeSet.Range.Negate(), Create(innerRangeSet.Left)),
                _ => new NegateRangeSet(inner),
            };
            _created[inner] = rangeSet;
            return rangeSet;
        }
        public NumberRangeSet Inner { get; }
        private NegateRangeSet(NumberRangeSet inner) => Inner = inner;
        public override long Height => Inner.Height;
        public override NumberRangeSet Add(NumberRange range) => Create(Inner.Add(range.Negate()));
        protected override long FindStartOfRangeContaining(long start) =>
            -Inner.FindEndOfRangeContaining(-start);
        protected override long FindEndOfRangeContaining(long end) =>
            -Inner.FindStartOfRangeContaining(-end);
        public override NumberRangeSet RemoveSmallerOrEqual(long number) =>
            Create(Inner.RemoveGreaterOrEqual(-number));
        public override NumberRangeSet RemoveGreaterOrEqual(long number) =>
            Create(Inner.RemoveSmallerOrEqual(-number));
        public override (NumberRangeSet left, NumberRangeSet right) SplitBefore(long number)
        {
            var (left, right) = Inner.SplitAfter(-number);
            return (Create(right), Create(left));
        }
        public override NumberRangeSet ApplyOffset(long offset) => Create(Inner.ApplyOffset(-offset));
        public override NumberRangeSet Negate() => Inner;
        public override NumberRange First() => Inner.Last().Negate();
        public override NumberRange Last() => Inner.First().Negate();
        public override NumberRangeSet Append(NumberRangeSet rangeSet) =>
            Create(Create(rangeSet).AppendImp(Inner));
        public override NumberRangeSet Remove(NumberRange range) => Create(Inner.Remove(range.Negate()));
        public override IEnumerator<NumberRange> GetEnumerator()
        {
            foreach (var range in Inner.Reverse())
                yield return range.Negate();
        }
        public override void BuildDot(DotBuilder builder)
        {
            builder
                .AddNode(this, ToString())
                .AddEdge(this, Inner);
            Inner.BuildDot(builder);
        }
        public override string ToString() => "-";
        public override NumberRangeSet NormalizeRoot()
        {
            var normalized = Inner.NormalizeRoot();
            return normalized is RangeSetNode root
                ? RangeSetNode.Create(Create(root.Right), root.Range.Negate(), Create(root.Left))
                : Create(normalized);
        }
    }

    private class RangeSetNode : NumberRangeSet
    {
        private static readonly Dictionary<(NumberRangeSet, NumberRange, NumberRangeSet), NumberRangeSet>
            _created = [];
        public static NumberRangeSet Create(NumberRangeSet left, NumberRange range, NumberRangeSet right)
        {
            if (_created.TryGetValue((left, range, right), out var rangeSet))
                return rangeSet;
            rangeSet = new RangeSetNode(left, range, right);
            _created[(left, range, right)] = rangeSet;
            return rangeSet;
        }
        public NumberRangeSet Left { get; }
        public NumberRange Range { get; }
        public NumberRangeSet Right { get; }
        public override long Height => Math.Max(Left.Height, Right.Height) + 1;
        public RangeSetNode(NumberRangeSet left, NumberRange range, NumberRangeSet right)
        {
            if (range == NumberRange.Empty)
                throw new InvalidOperationException();
            Left = left;
            Range = range;
            Right = right;
        }

        public override NumberRangeSet Add(NumberRange range)
        {
            if (range == NumberRange.Empty)
                return this;
            if (range.End < Range.Start - 1)
                return Create(Left.Add(range), Range, Right);
            if (range.Start > Range.End + 1)
                return Create(Left, Range, Right.Add(range));
            var startOfRange = range.Start < Range.Start
                ? Left.FindStartOfRangeContaining(range.Start)
                : Range.Start;
            var endOfRange = range.End > Range.End
                ? Right.FindEndOfRangeContaining(range.End)
                : Range.End;
            var left = Left.RemoveGreaterOrEqual(startOfRange);
            var right = Right.RemoveSmallerOrEqual(endOfRange);
            return Create(left, (startOfRange, endOfRange), right);
        }
        protected override long FindStartOfRangeContaining(long start)
        {
            if (start > Range.End + 1)
                return start;
            if (start >= Range.Start)
                return Range.Start;
            return Left.FindStartOfRangeContaining(start);
        }
        protected override long FindEndOfRangeContaining(long end)
        {
            if (end < Range.Start - 1)
                return end;
            if (end <= Range.End)
                return Range.End;
            return Right.FindEndOfRangeContaining(end);
        }
        public override NumberRangeSet RemoveSmallerOrEqual(long number)
        {
            if (number > Range.End)
                return Right.RemoveSmallerOrEqual(number);
            if (number < Range.Start)
                return Create(Left.RemoveSmallerOrEqual(number), Range, Right);
            return number == Range.End
                ? Right
                : Right.Add(NumberRange.FromPair(number + 1, Range.End));
        }
        public override NumberRangeSet RemoveGreaterOrEqual(long number)
        {
            if (number < Range.Start)
                return Left.RemoveGreaterOrEqual(number);
            if (number > Range.End)
                return Create(Left, Range, Right.RemoveGreaterOrEqual(number));
            return number == Range.Start
                ? Left
                : Left.Add(NumberRange.FromPair(Range.Start, number - 1));
        }
        public override (NumberRangeSet left, NumberRangeSet right) SplitBefore(long number)
        {
            if (number == Range.Start)
                return (Left, Right.Add(Range));
            if (number == Range.End + 1)
                return (Left.Add(Range), Right);
            if (number > Range.Start && number <= Range.End)
                return (Left.Add((Range.Start, number - 1)), Right.Add((number, Range.End)));
            if (number < Range.Start)
            {
                var (leftLeft, leftRight) = Left.SplitBefore(number);
                return (leftLeft, Create(leftRight, Range, Right));
            }
            var (rightLeft, rightRight) = Right.SplitBefore(number);
            return (Create(Left, Range, rightLeft), rightRight);
        }
        public override NumberRangeSet ApplyOffset(long offset) => OffsetRangeSet.Create(offset, this);
        public override NumberRangeSet Negate() => NegateRangeSet.Create(Create(Left, Range, Right));
        public override NumberRange First() => Left == Empty ? Range : Left.First();
        public override NumberRange Last() => Right == Empty ? Range : Right.Last();
        public override NumberRangeSet Append(NumberRangeSet rangeSet) => AppendImp(rangeSet);

        public override NumberRangeSet Remove(NumberRange range)
        {
            if (range == NumberRange.Empty)
                return this;
            var newLeft = range.Start < Range.Start ? Left.Remove(range) : Left;
            var newRight = range.End > Range.End ? Right.Remove(range) : Right;
            if (range.End < Range.Start)
                return Left == newLeft ? this : Create(newLeft, Range, Right);
            if (range.Start > Range.End)
                return Right == newRight ? this : Create(Left, Range, newRight);

            NumberRangeSet newNode;
            if (newLeft == Empty)
                newNode = newRight;
            else
                if (newRight == Empty)
                    newNode = newLeft;
                else
                {
                    if (_random.Next(2) == 0)
                    {
                        var leftLast = newLeft.Last();
                        newNode = Create(newLeft.Remove(leftLast), leftLast, newRight);
                    }
                    else
                    {
                        var rightFirst = newRight.First();
                        newNode = Create(newLeft, rightFirst, newRight.Remove(rightFirst));
                    }
                }

            var (leftRange, _) = Range.SplitBefore(range.Start);
            var (_, rightRange) = Range.SplitAfter(range.End);

            return newNode.Add(leftRange).Add(rightRange);
        }

        public override IEnumerator<NumberRange> GetEnumerator()
        {
            foreach (var range in Left)
            {
                yield return range;
            }
            yield return Range;
            foreach (var range in Right)
            {
                yield return range;
            }
        }
        public override void BuildDot(DotBuilder builder)
        {
            builder.AddNode(this, ToString());
            if (Left != Empty)
            {
                builder.AddEdge(this, Left);
                Left.BuildDot(builder);
            }
            if (Right != Empty)
            {
                builder.AddEdge(this, Right);
                Right.BuildDot(builder);
            }
        }
        public override string ToString() => Range.ToString();
        public override NumberRangeSet NormalizeRoot() => this;
    }

    private static readonly Random _random = new(982451653);
    public static NumberRangeSet Empty { get; } = new EmptyRangeSet();
    public abstract long Height { get; }

    public (NumberRangeSet left, NumberRangeSet right) SplitAfter(long number) => SplitBefore(number + 1);
    public void Dot(TextWriter writer, string graphName)
    {
        var builder = new DotBuilder(graphName);
        BuildDot(builder);
        builder.Build(writer);
    }

    public abstract NumberRangeSet Add(NumberRange range);
    protected abstract long FindStartOfRangeContaining(long start);
    protected abstract long FindEndOfRangeContaining(long end);
    public abstract NumberRangeSet RemoveSmallerOrEqual(long number);
    public abstract NumberRangeSet RemoveGreaterOrEqual(long number);
    public abstract (NumberRangeSet left, NumberRangeSet right) SplitBefore(long number);
    public abstract NumberRangeSet ApplyOffset(long offset);
    public abstract NumberRangeSet Negate();
    public abstract NumberRange First();
    public abstract NumberRange Last();
    public abstract NumberRangeSet Append(NumberRangeSet rangeSet);
    public abstract NumberRangeSet Remove(NumberRange range);
    /// <summary>
    /// This is there to make sure the root is a binary node or empty node, not an offset or negate.
    /// This makes for better dot graphs, does not affect any other aspect of the range set.
    /// </summary>
    /// <returns>A range set with the root normalized.</returns>
    public abstract NumberRangeSet NormalizeRoot();
    public abstract void BuildDot(DotBuilder builder);
    public abstract override string ToString();

    public abstract IEnumerator<NumberRange> GetEnumerator();
    IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();

    private NumberRangeSet AppendImp(NumberRangeSet rangeSet)
    {
        if (rangeSet == Empty)
            return this;

        var leftLast = Last();
        var rightFirst = rangeSet.First();

        if (rightFirst.Start < leftLast.Start || leftLast.End > rightFirst.End)
            throw new NotSupportedException();

        return leftLast.End < rightFirst.Start - 1
            ? _random.Next(2) == 0
                ? RangeSetNode.Create(this, rightFirst, rangeSet.Remove(rightFirst))
                : RangeSetNode.Create(Remove(leftLast), leftLast, rangeSet)
            : RangeSetNode.Create(Remove(leftLast), (leftLast.Start, rightFirst.End), rangeSet.Remove(rightFirst));
    }
}
