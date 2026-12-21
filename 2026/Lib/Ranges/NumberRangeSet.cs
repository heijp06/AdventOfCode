using System.Collections;

namespace Lib.Ranges;

/// <summary>
/// Represents a set of ranges.
/// </summary>
public abstract class NumberRangeSet : IEnumerable<NumberRange>
{
    private class EmptyRangeSet : NumberRangeSet
    {
        public override NumberRangeSet Add(NumberRange range) =>
            range == NumberRange.Empty ? Empty : new RangeSetNode(Empty, range, Empty);
        protected override long FindStartOfRangeContaining(long start) => start;
        protected override long FindEndOfRangeContaining(long end) => end;
        public override NumberRangeSet RemoveSmallerOrEqual(long number) => Empty;
        public override NumberRangeSet RemoveGreaterOrEqual(long number) => Empty;
        public override IEnumerator<NumberRange> GetEnumerator() { yield break; }
        public override (NumberRangeSet left, NumberRangeSet right) SplitBefore(long where) => (Empty, Empty);
        public override NumberRangeSet Offset(long offset) => Empty;
        public override NumberRangeSet Negate() => Empty;
        public override NumberRange First() => NumberRange.Empty;
        public override NumberRange Last() => NumberRange.Empty;
        public override NumberRangeSet Append(NumberRangeSet rangeSet) => rangeSet;
        public override NumberRangeSet Remove(NumberRange range) => Empty;
    }

    private class RangeSetNode : NumberRangeSet
    {
        private readonly NumberRangeSet _left;
        private readonly NumberRange _range;
        private readonly NumberRangeSet _right;

        public RangeSetNode(NumberRangeSet left, NumberRange range, NumberRangeSet right)
        {
            if (range == NumberRange.Empty)
                throw new InvalidOperationException();
            _left = left;
            _range = range;
            _right = right;
        }

        public override NumberRangeSet Add(NumberRange range)
        {
            if (range == NumberRange.Empty)
                return this;
            if (range.End < _range.Start - 1)
                return new RangeSetNode(_left.Add(range), _range, _right);
            if (range.Start > _range.End + 1)
                return new RangeSetNode(_left, _range, _right.Add(range));
            var startOfRange = range.Start < _range.Start
                ? _left.FindStartOfRangeContaining(range.Start)
                : _range.Start;
            var endOfRange = range.End > _range.End
                ? _right.FindEndOfRangeContaining(range.End)
                : _range.End;
            var left = _left.RemoveGreaterOrEqual(startOfRange);
            var right = _right.RemoveSmallerOrEqual(endOfRange);
            return new RangeSetNode(left, (startOfRange, endOfRange), right);
        }
        protected override long FindStartOfRangeContaining(long start)
        {
            if (start > _range.End + 1)
                return start;
            if (start >= _range.Start)
                return _range.Start;
            return _left.FindStartOfRangeContaining(start);
        }
        protected override long FindEndOfRangeContaining(long end)
        {
            if (end < _range.Start - 1)
                return end;
            if (end <= _range.End)
                return _range.End;
            return _right.FindEndOfRangeContaining(end);
        }
        public override NumberRangeSet RemoveSmallerOrEqual(long number)
        {
            if (number > _range.End)
                return _right.RemoveSmallerOrEqual(number);
            if (number < _range.Start)
                return new RangeSetNode(_left.RemoveSmallerOrEqual(number), _range, _right);
            return number == _range.End
                ? _right
                : _right.Add(NumberRange.FromPair(number + 1, _range.End));
        }
        public override NumberRangeSet RemoveGreaterOrEqual(long number)
        {
            if (number < _range.Start)
                return _left.RemoveGreaterOrEqual(number);
            if (number > _range.End)
                return new RangeSetNode(_left, _range, _right.RemoveGreaterOrEqual(number));
            return number == _range.Start
                ? _left
                : _left.Add(NumberRange.FromPair(_range.Start, number - 1));
        }
        public override (NumberRangeSet left, NumberRangeSet right) SplitBefore(long where)
        {
            if (where == _range.Start)
                return (_left, _right.Add(_range));
            if (where == _range.End + 1)
                return (_left.Add(_range), _right);
            if (where > _range.Start && where <= _range.End)
                return (_left.Add((_range.Start, where - 1)), _right.Add((where, _range.End)));
            if (where < _range.Start)
            {
                var (leftLeft, leftRight) = _left.SplitBefore(where);
                return (leftLeft, new RangeSetNode(leftRight, _range, _right));
            }
            var (rightLeft, rightRight) = _right.SplitBefore(where);
            return (new RangeSetNode(_left, _range, rightLeft), rightRight);
        }
        public override NumberRangeSet Offset(long offset) =>
            new RangeSetNode(_left.Offset(offset), _range.Offset(offset), _right.Offset(offset));
        public override NumberRangeSet Negate() =>
            new RangeSetNode(_right.Negate(), _range.Negate(), _left.Negate());
        public override NumberRange First() => _left == Empty ? _range : _left.First();
        public override NumberRange Last() => _right == Empty ? _range : _right.Last();
        public override NumberRangeSet Append(NumberRangeSet rangeSet)
        {
            if (rangeSet == Empty)
                return this;

            var leftLast = Last();
            var rightFirst = rangeSet.First();

            if (rightFirst.Start < leftLast.Start || leftLast.End > rightFirst.End)
                throw new NotSupportedException();

            return leftLast.End < rightFirst.Start - 1
                ? new RangeSetNode(this, rightFirst, rangeSet.Remove(rightFirst))
                : new RangeSetNode(Remove(leftLast), (leftLast.Start, rightFirst.End), rangeSet.Remove(rightFirst));
        }
        public override NumberRangeSet Remove(NumberRange range)
        {
            if (range == NumberRange.Empty)
                return this;
            var newLeft = range.Start < _range.Start ? _left.Remove(range) : _left;
            var newRight = range.End > _range.End ? _right.Remove(range) : _right;
            if (range.End < _range.Start)
                return _left == newLeft ? this : new RangeSetNode(newLeft, _range, _right);
            if (range.Start > _range.End)
                return _right == newRight ? this : new RangeSetNode(_left, _range, newRight);

            var (leftRange, _) = _range.SplitBefore(range.Start);
            var (_, rightRange) = _range.SplitAfter(range.End);

            NumberRangeSet newNode;
            if (newLeft == Empty)
                newNode = newRight;
            else
                if (newRight == Empty)
                    newNode = newLeft;
                else
                {
                    var leftLast = newLeft.Last();
                    newLeft = newLeft.Remove(leftLast);
                    newNode = new RangeSetNode(newLeft, leftLast, newRight);
                }

            return newNode.Add(leftRange).Add(rightRange);
            //if (leftRange == NumberRange.Empty && rightRange == NumberRange.Empty)
            //{
            //    if (newLeft == Empty)
            //        return newRight == Empty ? Empty : newRight;
            //    if (newRight == Empty)
            //        return newLeft;
            //    var leftLast = newLeft.Last();
            //    newLeft = newLeft.Remove(leftLast);
            //    return new RangeSetNode(newLeft, leftLast, newRight);
            //}

            //if (leftRange != NumberRange.Empty && rightRange != NumberRange.Empty)
            //{
            //    if (newLeft == Empty)
            //        return newRight == Empty
            //            ? new RangeSetNode(new RangeSetNode(Empty, leftRange, Empty), rightRange, Empty)
            //            : 

        }

        public override IEnumerator<NumberRange> GetEnumerator()
        {
            foreach (var range in _left)
            {
                yield return range;
            }
            yield return _range;
            foreach (var range in _right)
            {
                yield return range;
            }
        }
    }

    public static NumberRangeSet Empty { get; } = new EmptyRangeSet();

    public abstract NumberRangeSet Add(NumberRange range);
    protected abstract long FindStartOfRangeContaining(long start);
    protected abstract long FindEndOfRangeContaining(long end);
    public abstract NumberRangeSet RemoveSmallerOrEqual(long number);
    public abstract NumberRangeSet RemoveGreaterOrEqual(long number);
    public abstract (NumberRangeSet left, NumberRangeSet right) SplitBefore(long where);
    public (NumberRangeSet left, NumberRangeSet right) SplitAfter(long where) => SplitBefore(where + 1);
    public abstract NumberRangeSet Offset(long offset);
    public abstract NumberRangeSet Negate();
    public abstract NumberRange First();
    public abstract NumberRange Last();
    public abstract NumberRangeSet Append(NumberRangeSet rangeSet);
    public abstract NumberRangeSet Remove(NumberRange range);

    public abstract IEnumerator<NumberRange> GetEnumerator();
    IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();
}
