using Lib;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        var nodes = rows
            .Skip(2)
            .Select(row => row.Ints().ToImmutableList())
            .Select(ints => new Node(ints[0], ints[1], ints[2], ints[3], ints[4]))
            .ToImmutableList();

        return nodes
            .SelectMany(a => nodes.Select(b => new { a, b }))
            .Count(item => item.a.Used != 0 && item.a != item.b && item.a.Used <= item.b.Avail);
    }

    public int Part2()
    {
        return -1;
    }
}
