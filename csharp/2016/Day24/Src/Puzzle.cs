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
        var lengths = new Dictionary<(Coordinate, Coordinate), int>();
        foreach (var permutation in rest.Permutations())
        {
            ImmutableArray<Coordinate> sequence = [start, .. permutation];
            var distance = 0;
            for (var i = 0; i < sequence.Length - 1; i++)
            {
                Coordinate coord1 = sequence[i];
                Coordinate coord2 = sequence[i + 1];
                if (!lengths.TryGetValue((coord1, coord2), out var length))
                {
                    graph.TryGetShortestRoute(coord1, coord2, out length);
                    lengths[(coord1, coord2)] = length;
                }
                distance += length;
            }
            if (!part1)
            {
                Coordinate coord1 = sequence[0];
                Coordinate coord2 = sequence[^1];
                if (!lengths.TryGetValue((coord1, coord2), out var length))
                {
                    graph.TryGetShortestRoute(coord1, coord2, out length);
                    lengths[(coord1, coord2)] = length;
                }
                distance += length;
            }
            result = Math.Min(result, distance);
        }

        return result;
    }
}
