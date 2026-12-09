using Lib;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public long Part1()
    {
        var grid = new Grid(rows);
        var loop = true;

        while (loop)
        {
            loop = false;
            for (var row = 0; row < grid.Height; row++)
            {
                for (var column = 0; column < grid.Width; column++)
                {
                    if (grid[(row, column)] != '.')
                        continue;

                    if (FillTile(grid, row, column, false))
                    {
                        loop = true;
                        continue;
                    }

                    if (FillTile(grid, row, column, true))
                        loop = true;
                }
            }
        }

        var total = 0L;

        for (var row = 0; row < grid.Height; row++)
        {
            for (var column = 0; column < grid.Width; column++)
            {
                var cost = grid[row, column] switch
                {
                    '|' => 2L,
                    '-' => 3,
                    'F' => 5,
                    '7' => 7,
                    'L' => 11,
                    'J' => 13,
                    _ => 0,
                };
                cost *= 1 + row + column * 1000;
                total += cost;
            }
        }

        return total;
    }

    private static bool FillTile(Grid grid, int row, int column, bool includeEmptyTiles)
    {
        var north = "|F7";
        var south = "|LJ";
        var west = "-FL";
        var east = "-7J";

        if (includeEmptyTiles)
        {
            north += '.';
            south += '.';
            west += '.';
            east += '.';
        }

        var up = row != 0 && north.Contains(grid[(row - 1, column)]);
        var down = row != grid.Height - 1 && south.Contains(grid[(row + 1, column)]);
        var left = column != 0 && west.Contains(grid[(row, column - 1)]);
        var right = column != grid.Width - 1 && east.Contains(grid[(row, column + 1)]);

        var count = new[] { up, down, left, right }.Count(b => b);
        if (includeEmptyTiles && count != 2)
            return false;

        if (up && down) { grid[(row, column)] = '|'; return true; }
        if (up && left) { grid[(row, column)] = 'J'; return true; }
        if (up && right) { grid[(row, column)] = 'L'; return true; }
        if (down && left) { grid[(row, column)] = '7'; return true; }
        if (down && right) { grid[(row, column)] = 'F'; return true; }
        if (left && right) { grid[(row, column)] = '-'; return true; }

        return false;
    }

    public int Part2()
    {
        return -1;
    }
}
