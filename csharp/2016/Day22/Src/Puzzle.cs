using Lib;
using Lib.Extensions;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        var nodes = GetNodes().Values;

        return nodes
            .SelectMany(a => nodes.Select(b => new { a, b }))
            .Count(item => item.a.Used != 0 && item.a != item.b && item.a.Used <= item.b.Avail);
    }

    public int Part2()
    {
        var nodes = GetNodes();
        var (height, width) = nodes.Values.Max(node => node.Y + 1, node => node.X + 1);
        var empty = nodes.Values.Single(node => node.Used == 0);
        var grid = new Grid(height, width);

        grid.Iterate((row, column) => grid[row, column] =
            (nodes[(column, row)].Used <= empty.Avail) ? '.' : '#');
        grid[empty.Y, empty.X] = '_';
        grid[0, width - 1] = 'G';

        grid.Dump();

        return -1;
    }

    private ImmutableDictionary<(int X, int Y), Node> GetNodes()
    {
        return rows
            .Skip(2)
            .Select(row => row.Ints().ToImmutableList())
            .ToImmutableDictionary(
                ints => (ints[0], ints[1]), ints => new Node(ints[0], ints[1], ints[2], ints[3], ints[4]));
    }
}
