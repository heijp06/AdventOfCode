using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public string Part1()
    {
        var instructions = new Instructions(rows);
        var result = instructions.Get("SHOVEL");
        return $"{result.Item1},{result.Item2}";
    }

    public string Part2()
    {
        var instructions = new Instructions(rows);
        var result = instructions.Get("X");
        return $"{result.Item1},{result.Item2}";
    }
}
