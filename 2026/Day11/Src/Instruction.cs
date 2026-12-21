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

    public NumberRangeSet GetInverseValues(NumberRangeSet values)
    {
        ImmutableList<long> longs = [.. _description.Longs(true)];
        var parts = _description.Split(' ');
        var a = longs[0];
        var transformed = parts[3] == "+" ? values.Offset(-a) : values.Negate().Offset(a);

        // equations without if
        if (longs.Count == 1)
            return transformed;

        // acc' = acc + a if acc < b: acc' - a < b -> split acc' - a before b take first
        //                                            split acc' before b take last
        // acc' = acc + a if acc > b: acc' - a > b -> split acc' - a after b take last
        //                                            split acc' -> after b take first
        // acc' = a - acc if acc < b: a - acc' < b -> split a - acc' before b take first
        //                                            split acc' before b take last
        // acc' = a - acc if acc > b: a - acc' > b -> split a - acc' after b take last
        //                                            split acc' after b take first
        var b = longs[1];
        NumberRangeSet left;
        NumberRangeSet right;
        if (parts[7] == "<")
        {
            (left, _) = transformed.SplitBefore(b);
            (_, right) = values.SplitBefore(b);
        }
        else
        {
            (_, right) = transformed.SplitAfter(b);
            (left, _) = values.SplitAfter(b);
        }

        return left.Append(right);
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
