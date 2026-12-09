using Lib;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public long Part1()
    {
        var grid = new Grid(rows);
        FillDeteministic(grid);
        return CalculateCost(grid);
    }

    public long Part2()
    {
        var grid = new Grid(rows);
        grid.Dump();
        if (grid.Find('.').Count() == 0)
            return CalculateCost(grid);
        var maxLength = grid.Width * grid.Height - grid.Find('#').Count();
        FillDeteministic(grid);
        grid.Dump();

        while (true)
        {
            for (var row = 0; row < grid.Height; row++)
            {
                for (var column = 0; column < grid.Width; column++)
                {
                    if (grid[row, column] == '.')
                    {
                        Grid? newGrid = null;
                        Grid? clone;
                        foreach (var possibility in GetPossibilities(grid, row, column).Distinct())
                        {
                            clone = new Grid(grid);
                            clone[row, column] = possibility;
                            FillDeteministic(clone);
                            var cycleLength = GetCycleLength(clone, row, column);
                            if (cycleLength == maxLength)
                                return CalculateCost(clone);
                            if (cycleLength <= 0)
                                if (newGrid != null)
                                {
                                    newGrid = null;
                                    break;
                                }
                                else
                                    newGrid = clone;
                        }
                        if (newGrid != null)
                        {
                            grid = newGrid;
                            grid.Dump();
                        }
                    }
                }
            }
        }
    }

    private int GetCycleLength(Grid grid, int row, int column)
    {
        var length = 1;
        var previous = (row, column);
        var current = (row, column);

        while (true)
        {
            var next = NextTile(grid, previous, current);
            if (next == (-1, -1))
                return -1;
            if (next == (row, column))
                return length;
            previous = current;
            current = next;
            length++;
        }
    }

    private (int row, int column) NextTile(Grid grid, (int row, int column) previous, (int row, int column) current)
    {
        (int, int) next1;
        (int, int) next2;
        var (row, column) = current;
        switch (grid[current])
        {
            case '|':
                next1 = (row - 1, column);
                next2 = (row + 1, column);
                break;
            case '-':
                next1 = (row, column - 1);
                next2 = (row, column + 1);
                break;
            case 'F':
                next1 = (row, column + 1);
                next2 = (row + 1, column);
                break;
            case 'L':
                next1 = (row, column + 1);
                next2 = (row - 1, column);
                break;
            case '7':
                next1 = (row, column - 1);
                next2 = (row + 1, column);
                break;
            case 'J':
                next1 = (row, column - 1);
                next2 = (row - 1, column);
                break;
            case '.':
                return (-1, -1);
            default:
                throw new NotSupportedException(grid[current].ToString());
        }
        return next1 == previous ? next2 : next1;
    }

    private IEnumerable<char> GetPossibilities(Grid grid, int row, int column)
    {
        var north = "|F7";
        var south = "|LJ";
        var west = "-FL";
        var east = "-7J";

        var up = row != 0 && north.Contains(grid[(row - 1, column)]);
        var down = row != grid.Height - 1 && south.Contains(grid[(row + 1, column)]);
        var left = column != 0 && west.Contains(grid[(row, column - 1)]);
        var right = column != grid.Width - 1 && east.Contains(grid[(row, column + 1)]);

        bool found = false;

        if (up && down) { grid[(row, column)] = '|'; yield return '|'; found = true; }
        else if (up && left) { grid[(row, column)] = 'J'; yield return 'J'; found = true; }
        else if (up && right) { grid[(row, column)] = 'L'; yield return 'L'; found = true; }
        else if (down && left) { grid[(row, column)] = '7'; yield return '7'; found = true; }
        else if (down && right) { grid[(row, column)] = 'F'; yield return 'F'; found = true; }
        else if (left && right) { grid[(row, column)] = '-'; yield return '-'; found = true; }

        if (found) yield break;

        north = ".|F7";
        south = ".|LJ";
        west = ".-FL";
        east = ".-7J";

        var up1 = !up && row != 0 && north.Contains(grid[(row - 1, column)]);
        var down1 = !down && row != grid.Height - 1 && south.Contains(grid[(row + 1, column)]);
        var left1 = !left && column != 0 && west.Contains(grid[(row, column - 1)]);
        var right1 = !right && column != grid.Width - 1 && east.Contains(grid[(row, column + 1)]);

        if (up)
        {
            if (down1) { grid[(row, column)] = '|'; yield return '|'; }
            if (left1) { grid[(row, column)] = 'J'; yield return 'J'; }
            if (right1) { grid[(row, column)] = 'L'; yield return 'L'; }
            yield break;
        }
        else if (down)
        {
            if (up1) { grid[(row, column)] = '|'; yield return '|'; }
            if (left1) { grid[(row, column)] = '7'; yield return '7'; }
            if (right1) { grid[(row, column)] = 'F'; yield return 'F'; }
            yield break;
        }
        else if (left)
        {
            if (up1) { grid[(row, column)] = 'J'; yield return 'J'; }
            if (down1) { grid[(row, column)] = '7'; yield return '7'; }
            if (right1) { grid[(row, column)] = '-'; yield return '-'; }
            yield break;
        }
        else if (right)
        {
            if (up1) { grid[(row, column)] = 'L'; yield return 'L'; }
            if (down1) { grid[(row, column)] = 'F'; yield return 'F'; }
            if (left1) { grid[(row, column)] = '-'; yield return '-'; }
            yield break;
        }

        if (up1 && down1) { grid[(row, column)] = '|'; yield return '|'; }
        if (up1 && left1) { grid[(row, column)] = 'J'; yield return 'J'; }
        if (up1 && right1) { grid[(row, column)] = 'L'; yield return 'L'; }
        if (down1 && left1) { grid[(row, column)] = '7'; yield return '7'; }
        if (down1 && right1) { grid[(row, column)] = 'F'; yield return 'F'; }
        if (left1 && right1) { grid[(row, column)] = '-'; yield return '-'; }
    }

    private static long CalculateCost(Grid grid)
    {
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

    private static void FillDeteministic(Grid grid)
    {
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
}
