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
        var graph = coordinates
            .Combinations(2)
            .Aggregate(new Graph<Coordinate, int>.Builder(), (acc, coords) =>
                acc.AddEdge(coords.First(), coords.Last(), grid.GetDistance(coords.First(), coords.Last())))
            .ToGraph();

        var start = coordinates[0];
        var rest = coordinates[1..];
        var result = int.MaxValue;
        foreach (var permutation in rest.Permutations())
        {
            ImmutableArray<Coordinate> sequence = [start, .. permutation];
            var distance = 0;
            for (int i = 0; i < sequence.Length - 1; i++)
            {
                graph.TryGetShortestRoute(sequence[i], sequence[i + 1], out var length);
                distance += length;
            }
            if (!part1)
            {
                graph.TryGetShortestRoute(sequence[0], sequence[^1], out var length);
                distance += length;
            }
            result = Math.Min(result, distance);
        }

        return result;
    }
}
