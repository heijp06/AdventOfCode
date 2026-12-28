using System.Collections.Immutable;
using System.Runtime.InteropServices;

namespace Lib.Extensions;

public static class GridExtensions
{
    extension(Grid grid)
    {
        /// <summary>
        /// For all points in the grid, get the shortest distance to the nearest exit.
        /// A value of -1 means an exit cannot be reached.
        /// </summary>
        /// <param name="grid">The <see cref="Grid"/>.</param>
        /// <param name="exits">The exits.</param>
        /// <returns>A matrix containing the distance to the nearest exit for each point in the grid.</returns>
        public int[,] GetDistances(params (int Row, int Column)[] exits)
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

        public int GetDistance(Coordinate coord1, Coordinate coord2)
        {
            HashSet<Coordinate> current = [coord1];
            HashSet<Coordinate> next = [];
            ImmutableList<Coordinate> directions = [(-1, 0), (0, 1), (1, 0), (0, -1)];
            var distances = new int[grid.Height, grid.Width];
            MemoryMarshal.CreateSpan(ref distances[0, 0], distances.Length).Fill(-1);
            distances[coord1.Row, coord1.Column] = 0;
            var step = 0;

            while (current.Count > 0)
            {
                step++;
                foreach (var coord in current)
                {
                    foreach (var direction in directions)
                    {
                        var newCoord = coord + direction;
                        if (newCoord == coord2)
                            return step;
                        var (newRow, newColumn) = ((int)newCoord.Row, (int)newCoord.Column);
                        if (grid.OnGrid((newRow, newColumn)) && grid[newRow, newColumn] != '#' &&
                            distances[newRow, newColumn] < 0)
                        {
                            distances[newRow, newColumn] = step;
                            next.Add((newRow, newColumn));
                        }
                    }
                }
                (current, next) = (next, current);
                next.Clear();
            }

            return -1;
        }
    }
}
