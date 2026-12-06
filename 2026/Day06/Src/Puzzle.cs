using Lib;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    private delegate (int Row, int Column) Transform((int Row, int Column) pair);

    public int Part1()
    {
        var grid = Parse();
        var size = grid.GetLength(0);

        return grid[size / 2, size / 2];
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

        var grid = Parse();
        var size = grid.GetLength(0);

        var id1 = Find(grid, 1);
        var id2 = Find(grid, 2);
        var id3 = Find(grid, 3);
        var idUnknown = Find(grid, locations.Unknown);

        Transform toZero = c => c.Translate((-id1.Row, -id1.Column));
        Transform fromZero = c => c.Translate((locations.ID1.Row, locations.ID1.Column));
        ImmutableList<Transform> flips = [CoordinateExtensions.Identity, CoordinateExtensions.Flip];
        ImmutableList<Transform> rotations = [
            CoordinateExtensions.Identity, CoordinateExtensions.Rotate90,
            CoordinateExtensions.Rotate180, CoordinateExtensions.Rotate270];

        foreach (var (flip, rotate) in flips.SelectMany(flip => rotations.Select(rotation => (flip, rotation))))
        {
            Transform transform = c => fromZero(rotate(flip(toZero(c))));
            if (transform(id2) == locations.ID2 && transform(id3) == locations.ID3)
            {
                var unknown = transform(idUnknown);
                return $"{unknown.Row},{unknown.Column}";
            }
        }

        throw new InvalidOperationException();
    }

    private static (int Row, int Column) Find(int[,] grid, int id)
    {
        int size = grid.GetLength(0);
        for (var row = 0; row < size; row++)
            for (var column = 0; column < size; column++)
                if (grid[row, column] == id)
                    return (row, column);
        throw new InvalidOperationException();
    }

    private int[,] Parse()
    {
        var lights = ParseCoordinates();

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

        return grid;
    }

    private ImmutableDictionary<int, ImmutableList<int>> ParseCoordinates()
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
}
