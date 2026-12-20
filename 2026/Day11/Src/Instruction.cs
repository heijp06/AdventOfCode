using Lib;
using Lib.Ranges;
using System.Collections.Immutable;

namespace Src;

internal class Instruction
{
    private readonly string _description;

    public Instruction(string description)
    {
        _description = description;
    }

    public override string ToString() => _description;
    public long GetValue(long acc)
    {
        ImmutableList<long> longs = [.. _description.Longs(true)];
        var parts = _description.Split(' ');
        if (longs.Count == 2)
        {
            if (parts[7] == "<" && acc >= longs[1] || parts[7] == ">" && acc <= longs[1])
                return acc;
        }
        return parts[3] == "+" ? acc + longs[0] : longs[0] - acc;
    }

    public (NumberRange, NumberRangeSet) GetInverseValues((NumberRange Range, NumberRangeSet RangeSet) values)
    {
        // acc = acc + a if acc < b - yes -> acc < a + b, no -> acc >= a + b ==> SplitBefore a + b == sum
        // acc = acc + a if acc > b - yes -> acc > a + b, no -> acc <= a + b ==> SplitAfter a + b == sum
        // acc = a - acc if acc < b - yes -> acc > a + b, no -> acc <= a + b ==> SplitAfter a + b == sum
        // acc = a - acc if acc > b - yes -> acc < a + b, no -> acc >= a + b ==> SplitBefore a + b == sum

        ImmutableList<long> longs = [.. _description.Longs(true)];
        var parts = _description.Split(' ');
        var a = longs[0];
        if (longs.Count == 1)
        {
            return parts[3] == "+"
                ? (values.Range.Offset(-a), values.RangeSet.Offset(-a))
                : (values.Range.Negate().Offset(a), values.RangeSet.Negate().Offset(a));
        }

        var b = longs[1];
        var sum = a + b;
        NumberRange range1;
        NumberRange range2;
        NumberRangeSet rangeSet1;
        NumberRangeSet rangeSet2;

        if (parts[3] == "+" && parts[7] == "<" || parts[3] == "-" && parts[7] == ">")
            ((range1, range2), (rangeSet1, rangeSet2)) =
                (values.Range.SplitBefore(sum), values.RangeSet.SplitBefore(sum));
        else
            ((range1, range2), (rangeSet1, rangeSet2)) =
                (values.Range.SplitAfter(sum), values.RangeSet.SplitAfter(sum));

        if (parts[3] == "+")
            if (parts[7] == "<")
                (range1, rangeSet1) = (range1.Offset(-a), rangeSet1.Offset(-a));
            else
                (range2, rangeSet2) = (range2.Offset(-a), rangeSet2.Offset(-a));
        else
            if (parts[7] == "<")
                (range2, rangeSet2) = (range2.Negate().Offset(a), rangeSet2.Negate().Offset(a));
            else
                (range1, rangeSet1) = (range1.Negate().Offset(a), rangeSet1.Negate().Offset(a));

        if (range1 == NumberRange.Empty)
            return (range2, rangeSet2);
        if (range2 == NumberRange.Empty)
            return (range1, rangeSet1);

        throw new NotImplementedException();
    }

    ////private Func<(NumberRange Range, NumberRangeSet RangeSet), (NumberRange, NumberRangeSet)> ParseInverse()
    ////{
    ////    ImmutableList<long> longs = [.. _description.Longs(true)];
    ////    var parts = _description.Split(' ');
    ////    if (longs.Count == 1)
    ////    {
    ////        return parts[3] == "+"
    ////            ? (tuple => (tuple.Range.Offset(-longs[1]), tuple.RangeSet.Offset(-longs[1])))
    ////            : (tuple => (tuple.Range.Negate().Offset(longs[1]), tuple.RangeSet.Negate().Offset(longs[1])));
    ////    }
    ////}
}
