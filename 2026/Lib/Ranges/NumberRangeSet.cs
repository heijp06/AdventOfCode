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
            range == NumberRange.Empty ? Empty : new RangeSetNode(Empty, range, Empty);
        protected override long FindStartOfRangeContaining(long start) => start;
        protected override long FindEndOfRangeContaining(long end) => end;
        public override NumberRangeSet RemoveSmallerOrEqual(long number) => Empty;
        public override NumberRangeSet RemoveGreaterOrEqual(long number) => Empty;
        public override (NumberRangeSet left, NumberRangeSet right) SplitBefore(long where) => (Empty, Empty);
        public override NumberRangeSet Offset(long offset) => Empty;
        public override NumberRangeSet Negate() => Empty;
        public override NumberRange First() => NumberRange.Empty;
        public override NumberRange Last() => NumberRange.Empty;
        public override NumberRangeSet Append(NumberRangeSet rangeSet) => rangeSet;
        public override NumberRangeSet Remove(NumberRange range) => Empty;
        public override IEnumerator<NumberRange> GetEnumerator() { yield break; }
    }

    private class OffsetRangeSet : NumberRangeSet
    {
        private readonly long _offset;
        private readonly NumberRangeSet _inner;
        public OffsetRangeSet(long offset, NumberRangeSet inner)
        {
            if (inner is OffsetRangeSet innerOffset)
            {
                _offset = offset + innerOffset._offset;
                _inner = innerOffset._inner;
            }
            else
            {
                _offset = offset;
                _inner = inner;
            }
        }
        public override long Height => _inner.Height;
        public override NumberRangeSet Add(NumberRange range) =>
            new OffsetRangeSet(_offset, _inner.Add(range.Offset(-_offset)));
        protected override long FindStartOfRangeContaining(long start) =>
            _inner.FindStartOfRangeContaining(start - _offset) + _offset;
        protected override long FindEndOfRangeContaining(long end) =>
            _inner.FindEndOfRangeContaining(end - _offset) + _offset;
        public override NumberRangeSet RemoveSmallerOrEqual(long number) =>
            new OffsetRangeSet(_offset, _inner.RemoveSmallerOrEqual(number - _offset));
        public override NumberRangeSet RemoveGreaterOrEqual(long number) =>
            new OffsetRangeSet(_offset, _inner.RemoveGreaterOrEqual(number - _offset));
        public override (NumberRangeSet left, NumberRangeSet right) SplitBefore(long where)
        {
            var (left, right) = _inner.SplitBefore(where - _offset);
            return (
                left == Empty ? Empty : new OffsetRangeSet(_offset, left),
                right == Empty ? Empty : new OffsetRangeSet(_offset, right));
        }
        public override NumberRangeSet Offset(long offset) =>
            offset + _offset == 0 ? _inner : new OffsetRangeSet(offset + _offset, _inner);
        public override NumberRangeSet Negate() => new OffsetRangeSet(-_offset, _inner.Negate());
        public override NumberRange First() => _inner.First().Offset(_offset);
        public override NumberRange Last() => _inner.Last().Offset(_offset);
        public override NumberRangeSet Append(NumberRangeSet rangeSet) =>
            new OffsetRangeSet(_offset, _inner.Append(rangeSet.Offset(-_offset)));
        public override NumberRangeSet Remove(NumberRange range) =>
            new OffsetRangeSet(_offset, _inner.Remove(range.Offset(-_offset)));
        public override IEnumerator<NumberRange> GetEnumerator()
        {
            foreach (var range in _inner)
                yield return range.Offset(_offset);
        }
    }

    private class RangeSetNode : NumberRangeSet
    {
        private readonly NumberRangeSet _left;
        private readonly NumberRange _range;
        private readonly NumberRangeSet _right;
        public override long Height => Math.Max(_left.Height, _right.Height) + 1;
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
        public override NumberRangeSet Offset(long offset) => new OffsetRangeSet(offset, this);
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
                ? _random.Next(2) == 0
                    ? new RangeSetNode(this, rightFirst, rangeSet.Remove(rightFirst))
                    : new RangeSetNode(Remove(leftLast), leftLast, rangeSet)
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
                        newNode = new RangeSetNode(newLeft.Remove(leftLast), leftLast, newRight);
                    }
                    else
                    {
                        var rightFirst = newRight.First();
                        newNode = new RangeSetNode(newLeft, rightFirst, newRight.Remove(rightFirst));
                    }
                }

            var (leftRange, _) = _range.SplitBefore(range.Start);
            var (_, rightRange) = _range.SplitAfter(range.End);

            return newNode.Add(leftRange).Add(rightRange);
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

    private readonly Random _random = new(982451653);
    public static NumberRangeSet Empty { get; } = new EmptyRangeSet();
    public abstract long Height { get; }

    public (NumberRangeSet left, NumberRangeSet right) SplitAfter(long where) => SplitBefore(where + 1);

    public abstract NumberRangeSet Add(NumberRange range);
    protected abstract long FindStartOfRangeContaining(long start);
    protected abstract long FindEndOfRangeContaining(long end);
    public abstract NumberRangeSet RemoveSmallerOrEqual(long number);
    public abstract NumberRangeSet RemoveGreaterOrEqual(long number);
    public abstract (NumberRangeSet left, NumberRangeSet right) SplitBefore(long where);
    public abstract NumberRangeSet Offset(long offset);
    public abstract NumberRangeSet Negate();
    public abstract NumberRange First();
    public abstract NumberRange Last();
    public abstract NumberRangeSet Append(NumberRangeSet rangeSet);
    public abstract NumberRangeSet Remove(NumberRange range);

    public abstract IEnumerator<NumberRange> GetEnumerator();
    IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();
}
