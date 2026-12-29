using Lib;
using Lib.Extensions;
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
        var lengths = new Dictionary<(Coordinate, Coordinate), int>();
        foreach (var coords in coordinates.Combinations(2))
        {
            var coord1 = coords.First();
            var coord2 = coords.Last();
            var length = grid.GetDistance(coord1, coord2);
            lengths[(coord1, coord2)] = length;
            lengths[(coord2, coord1)] = length;
        }

        var start = coordinates[0];
        var rest = coordinates[1..];
        var result = int.MaxValue;
        foreach (var permutation in rest.Permutations())
        {
            ImmutableArray<Coordinate> sequence = [start, .. permutation];
            var distance = 0;
            for (var i = 0; i < sequence.Length - 1; i++)
                distance += lengths[(sequence[i], sequence[i + 1])];
            if (!part1)
                distance += lengths[(sequence[0], sequence[^1])];
            result = Math.Min(result, distance);
        }

        return result;
    }
}
