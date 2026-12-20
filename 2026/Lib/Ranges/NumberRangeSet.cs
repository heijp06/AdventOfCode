namespace Lib.Ranges;

/// <summary>
/// Represents a set of ranges.
/// </summary>
public abstract class NumberRangeSet
{
    private class EmptyRangeSet : NumberRangeSet
    {
        public override NumberRangeSet Add(NumberRange range)
        {
            return new RangeSetNode(range);
        }
    }

    private class RangeSetNode : NumberRangeSet
    {
        private readonly NumberRange _range;
        private readonly NumberRangeSet _left;
        private readonly NumberRangeSet _right;

        public RangeSetNode(NumberRange range)
        {
            _range = range;
            _left = Empty;
            _right = Empty;
        }

        public override NumberRangeSet Add(NumberRange range)
        {
            throw new NotImplementedException();
        }
    }

    public static NumberRangeSet Empty { get; } = new EmptyRangeSet();

    public abstract NumberRangeSet Add(NumberRange range);
}
