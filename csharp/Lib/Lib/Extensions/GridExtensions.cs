using System.Collections.Immutable;

namespace Lib.Extensions;

public static class GridExtensions
{
    /// <summary>
    /// For all points in the grid, get the shortest distance to the nearest exit.
    /// A value of -1 means an exit cannot be reached.
    /// </summary>
    /// <param name="grid">The <see cref="Grid"/>.</param>
    /// <param name="exits">The exits.</param>
    /// <returns>A matrix containing the distance to the nearest exit for each point in the grid.</returns>
    public static int[,] GetDistances(this Grid grid, params (int Row, int Column)[] exits)
    {
        HashSet<(int, int)> current = [.. exits];
        HashSet<(int, int)> next = [];
        ImmutableList<(int, int)> directions = [(-1, 0), (0, 1), (1, 0), (0, -1)];
        var distances = new int[grid.Height, grid.Width];
        grid.Iterate((row, column) => distances[row, column] = -1);
        foreach (var (r, c) in exits)
            distances[r, c] = 0;
        var step = 0;

        while (current.Count > 0)
        {
            step++;
            foreach (var (row, column) in current)
            {
                foreach (var (dRow, dColumn) in directions)
                {
                    var (newRow, newColumn) = (row + dRow, column + dColumn);
                    if (newRow >= 0 && newRow < grid.Height &&
                        newColumn >= 0 && newColumn < grid.Width &&
                        grid[newRow, newColumn] != '#' && distances[newRow, newColumn] < 0)
                    {
                        distances[newRow, newColumn] = step;
                        next.Add((newRow, newColumn));
                    }
                }
            }
            (current, next) = (next, current);
            next.Clear();
        }

        return distances;
    }
}
