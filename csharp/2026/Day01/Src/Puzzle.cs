using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public long Part1() => rows
        .CountBy(s => s)
        .OrderByDescending(kvp => kvp.Value)
        .Take(3)
        .Select(g => Convert.ToInt64(g.Key))
        .Aggregate((acc, l) => acc * l);

    public long Part2()
    {
        return rows
        .CountBy(s => s)
        .OrderBy(kvp => kvp.Value)
        .Take(3)
        .Select(g => Convert.ToInt64(g.Key))
        .Aggregate((acc, l) => acc * l);
    }
}
