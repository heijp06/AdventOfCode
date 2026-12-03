using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        var pos = 0;
        var prev = 0;
        const string s = "roygbv";

        foreach (var c in rows[0])
        {
            var next = s.IndexOf(c);
            pos += next > prev ? next - prev : s.Length - prev + next;
            prev = next;
        }

        return pos;
    }

    public int Part2()
    {
        var input = rows[0];
        return 6 * input.Length - input.Aggregate(0, (acc, c) => Math.Max(acc, "rvbgyo".IndexOf(c)));
    }
}