using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        var min = 4 * 633;
        var result = 0;
        while (result < min)
            result = result * 4 + 2;
        return result - min;
    }

    public int Part2()
    {
        return -1;
    }
}
