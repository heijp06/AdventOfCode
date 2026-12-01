using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public long Part1() => rows
        .GroupBy(s => s)
        .OrderByDescending(g => g.Count())
        .Take(3)
        .Select(g => Convert.ToInt64(g.Key))
        .Aggregate(1L, (acc, l) => acc * l);

    public long Part2() => rows
        .GroupBy(s => s)
        .OrderBy(g => g.Count())
        .Take(3)
        .Select(g => Convert.ToInt64(g.Key))
        .Aggregate(1L, (acc, l) => acc * l);
}
