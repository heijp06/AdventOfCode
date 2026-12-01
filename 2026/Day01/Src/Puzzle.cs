using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public long Part1() => rows
            .GroupBy(s => s)
            .OrderByDescending(s => s.Count())
            .Take(3)
            .Select(s => Convert.ToInt64(s.Key))
            .Aggregate(1L, (acc, l) => acc * l);

    public long Part2() => rows
            .GroupBy(s => s)
            .OrderBy(s => s.Count())
            .Take(3)
            .Select(s => Convert.ToInt64(s.Key))
            .Aggregate(1L, (acc, l) => acc * l);
}
