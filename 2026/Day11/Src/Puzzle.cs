using Lib.Ranges;
using Lib.TextWriters;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public long Part1()
    {
        return rows
            .Select(row => new Instruction(row))
            .Aggregate(2026L, (acc, instruction) => instruction.GetValue(acc));
    }

    public long Part2()
    {
        var range = NumberRange.FromNumber(2026);
        var rangeSet = NumberRangeSet.Empty.Add(range);

        NumberRangeSet result = rows
            .Reverse()
            .Select(row => new Instruction(row))
            .Aggregate(rangeSet, (acc, instruction) => instruction.GetInverseValues(acc));

        result.Dot(new ConsoleAndDebugWriter(), "\"Day 11, example\"");

        return result
            .Sum(range => range.Length);
    }
}
