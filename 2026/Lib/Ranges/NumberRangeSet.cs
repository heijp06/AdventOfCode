using System.Collections;

namespace Lib.Ranges;

/// <summary>
/// Represents a set of ranges.
/// </summary>
public abstract class NumberRangeSet : IEnumerable<NumberRange>
{
    private class EmptyRangeSet : NumberRangeSet
    {
        public override NumberRangeSet Add(NumberRange range) => new RangeSetNode(Empty, range, Empty);
        protected override long FindStartOfRangeContaining(long start) => start;
        protected override long FindEndOfRangeContaining(long end) => end;
        protected override NumberRangeSet RemoveSmallerOrEqual(long number) => this;
        protected override NumberRangeSet RemoveGreaterOrEqual(long number) => this;
        public override IEnumerator<NumberRange> GetEnumerator() { yield break; }
    }

    private class RangeSetNode : NumberRangeSet
    {
        private readonly NumberRangeSet _left;
        private readonly NumberRange _range;
        private readonly NumberRangeSet _right;

        public RangeSetNode(NumberRangeSet left, NumberRange range, NumberRangeSet right)
        {
            _left = left;
            _range = range;
            _right = right;
        }

        public override NumberRangeSet Add(NumberRange range)
        {
            if (range.End < _range.Start - 1) return new RangeSetNode(_left.Add(range), _range, _right);
            if (range.Start > _range.End + 1) return new RangeSetNode(_left, _range, _right.Add(range));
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
            if (start > _range.End + 1) return start;
            if (start >= _range.Start) return _range.Start;
            return _left.FindStartOfRangeContaining(start);
        }
        protected override long FindEndOfRangeContaining(long end)
        {
            if (end < _range.Start - 1) return end;
            if (end <= _range.End) return _range.End;
            return _right.FindEndOfRangeContaining(end);
        }
        protected override NumberRangeSet RemoveSmallerOrEqual(long number)
        {
            if (number > _range.End)
                return _right.RemoveSmallerOrEqual(number);
            if (number < _range.Start)
                return new RangeSetNode(_left.RemoveSmallerOrEqual(number), _range, _right);
            if (number == _range.End)
                return _right;

            // Add will probably not hit this, wait until split before or after.
            throw new NotImplementedException();
            //return new RangeSetNode(Empty /*TODO: Balance*/, NumberRange.FromPair(number, _range.End), _right);
        }
        protected override NumberRangeSet RemoveGreaterOrEqual(long number)
        {
            if (number < _range.Start)
                return _left.RemoveGreaterOrEqual(number);
            if (number > _range.End)
                return new RangeSetNode(_left, _range, _right.RemoveGreaterOrEqual(number));
            if (number == _range.Start)
                return _left;

            // Add will probably not hit this, wait until split before or after.
            throw new NotImplementedException();
            //return new RangeSetNode(_left, NumberRange.FromPair(_range.Start, number), Empty /*TODO: Balance*/);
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
    protected abstract NumberRangeSet RemoveSmallerOrEqual(long number);
    protected abstract NumberRangeSet RemoveGreaterOrEqual(long number);

    public abstract IEnumerator<NumberRange> GetEnumerator();
    IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();
}
