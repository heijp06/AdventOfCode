using Lib;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        var lights = Parse();

        var width = (int)Math.Sqrt(lights.Count);

        if (width % 2 == 0)
            throw new InvalidOperationException();

        var grid = new int[width, width];

        for (int row = 0; row < width; row++)
        {
            if (row == 0)
            {
                grid[0, 0] = lights.First(kvp => kvp.Value.Count == 2).Key;
            }
            else
            {
                ImmutableList<int> seen = row == 1 ? [grid[row - 1, 1]] : [grid[row - 1, 1], grid[row - 2, 0]];
                grid[row, 0] = grid[row, 0] = lights[grid[row - 1, 0]].Single(light => !seen.Contains(light));
            }
            for (int column = 1; column < width; column++)
            {
                if (row == 0)
                {
                    var count = column < width - 1 ? 3 : 2;
                    var seen = column > 1 ? grid[0, column - 2] : -1;
                    grid[0, column] = lights[grid[0, column - 1]]
                        .First(light => light != seen && lights[light].Count == count);
                }
                else
                {
                    grid[row, column] = lights[grid[row, column - 1]]
                        .Intersect(lights[grid[row - 1, column]])
                        .Single(light => grid[row - 1, column - 1] != light);
                }
            }
        }

        return grid[width / 2, width / 2];
    }

    private ImmutableDictionary<int, ImmutableList<int>> Parse()
    {
        var dict = new Dictionary<int, ImmutableList<int>>();
        foreach (var (light, neighbors) in rows
            .Select(row => row.Ints())
            .Select(ints => (ints.First(), ints.Skip(1).ToImmutableList())))
        {
            if (dict.TryGetValue(light, out var list))
                dict[light] = [.. list, .. neighbors];
            else
                dict[light] = neighbors;
            foreach (var neighbor in neighbors)
                if (dict.TryGetValue(neighbor, out list))
                    dict[neighbor] = [.. list, light];
                else
                    dict[neighbor] = [light];
        }
        return dict.ToImmutableDictionary();
    }

    public string Part2(Locations? locations = null)
    {
        locations ??= new()
        {
            ID1 = (47, 30),
            ID2 = (29, 59),
            ID3 = (56, 35),
            Unknown = 2026
        };

        return "-1";
    }
}
