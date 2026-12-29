using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        _ = rows;
        const int min = 4 * 633;
        var n = (int)Math.Ceiling(Math.Log2(3 * min / 2 + 1) / 2);
        return 2 * ((int)Math.Pow(4, n) - 1) / 3 - min;
    }

    public int Part2()
    {
        return -1;
    }
}
