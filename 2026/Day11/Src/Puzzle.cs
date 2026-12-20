using Lib;
using Lib.Ranges;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public long Part1()
    {
        return rows
            .Select(Parse)
            .Aggregate(2026L, (acc, instruction) => instruction.GetValue(acc));
    }

    public int Part2()
    {
        var range = NumberRange.FromNumber(2026);
        var rangeSet = NumberRangeSet.Empty.Add(range);

        return -1;
    }

    private Instruction Parse(string row)
    {
        ImmutableList<long> longs = [.. row.Longs(true)];
        var parts = row.Split(' ');
        Func<long, long> operation = parts[3] == "+"
            ? acc => acc + longs[0]
            : acc => longs[0] - acc;
        Func<long, bool> condition = parts.Length == 5
            ? _ => true
            : parts[7] == "<"
                ? acc => acc < longs[1]
                : acc => acc > longs[1];
        return new Instruction(row, operation, condition);
    }
}
