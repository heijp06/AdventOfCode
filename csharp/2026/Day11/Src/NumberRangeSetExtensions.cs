using Lib.Ranges;

namespace Src;

public static class NumberRangeSetExtensions
{
    public static long GetNumberOfLocationIds(this NumberRangeSet rangeSet)
    {
        Dictionary<NumberRangeSet, long> counts = [];

        return GetCounts(rangeSet);

        long GetCounts(NumberRangeSet rangeSet)
        {
            if (counts.TryGetValue(rangeSet, out var count))
                return count;

            count = rangeSet switch
            {
                NumberRangeSet.EmptyRangeSet => 0,
                NumberRangeSet.OffsetRangeSet offset => GetCounts(offset.Inner),
                NumberRangeSet.NegateRangeSet negate => GetCounts(negate.Inner),
                NumberRangeSet.RangeSetNode node => GetCounts(node.Left) + node.Range.Length + GetCounts(node.Right),
                _ => throw new NotSupportedException()
            };

            counts[rangeSet] = count;

            return count;
        }
    }
}
