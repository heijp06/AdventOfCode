using Lib;
using Lib.Extensions;
using Lib.Graphs;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        return Solve(true);
    }

    public int Part2()
    {
        return Solve(false);
    }

    private int Solve(bool part1)
    {
        var grid = new Grid(rows);
        var coordinates = grid
            .Where(item => char.IsDigit(item.Char))
            .OrderBy(item => item.Char)
            .Select(item => item.Coordinate)
            .ToImmutableArray();
        var radix = coordinates.Length;
        var lengths = new int[radix * radix];
        foreach (var indexes in Enumerable.Range(0, radix).Combinations(2))
        {
            var index1 = indexes.First();
            var index2 = indexes.Last();
            var length = grid.GetDistance(coordinates[index1], coordinates[index2]);
            lengths[radix * index1 + index2] = length;
            lengths[radix * index2 + index1] = length;
        }

        var start = coordinates[0];
        var rest = coordinates[1..];
        var result = int.MaxValue;
        foreach (var permutation in Enumerable.Range(1, radix - 1).Permutations())
        {
            ImmutableArray<int> sequence = [0, .. permutation];
            var distance = 0;
            for (var i = 0; i < sequence.Length - 1; i++)
                distance += lengths[radix * sequence[i] + sequence[i + 1]];
            if (!part1)
                distance += lengths[radix * sequence[0] + sequence[^1]];
            result = Math.Min(result, distance);
        }

        return result;
    }
}
