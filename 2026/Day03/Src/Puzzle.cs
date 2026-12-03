using Lib;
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
        ImmutableList<(int, int)> trees = [.. grid.Find('#')];
        var squares = 0;

        foreach (var (row1, column1) in trees)
        {
            foreach (var (row2, column2) in trees)
            {
                if ((row1, column1).CompareTo((row2, column2)) >= 0 || (part1 && row1 != row2)) continue;

                var dRow = row2 - row1;
                var dColumn = column2 - column1;

                var (row3, column3) = (0, 0);
                var (row4, column4) = (0, 0);

                if (dColumn >= 0)
                {
                    (row3, column3) = (row1 + dColumn, column1 - dRow);
                    (row4, column4) = (row2 + dColumn, column2 - dRow);
                }
                else
                {
                    (row3, column3) = (row1 - dColumn, column1 + dRow);
                    (row4, column4) = (row2 - dColumn, column2 + dRow);
                }

                if ((row2, column2).CompareTo((row3, column3)) < 0 &&
                    (row2, column2).CompareTo((row4, column4)) < 0 &&
                    grid.OnGrid((row3, column3)) && grid.OnGrid((row4, column4)) &&
                    grid[(row3, column3)] == '#' && grid[(row4, column4)] == '#')
                {
                    squares++;
                }
            }
        }

        return squares;
    }
}
