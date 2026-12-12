using Lib;
using System.Text;

namespace Src;

public abstract class Room // Haha!
{
    private Room()
    {
    }

    private class EmptyRoom : Room
    {
    }

    public static Room Create(char name, Grid recursive, Grid mundane)
    {
        var mid = mundane.Width / 2;
        var full = mundane.Width - 1;

        var north = (0, mid);
        var west = (mid, 0);
        var east = (mid, full);
        var south = (full, mid);

        var lengthNW = Path(mundane, north, west);
        var lengthNE = Path(mundane, north, east);
        var lengthNS = Path(mundane, north, south);
        var lengthWE = Path(mundane, west, east);
        var lengthWS = Path(mundane, west, south);
        var lengthES = Path(mundane, east, south);

        var sb = new StringBuilder().Append(name).Append(": ");
        if (lengthNW + lengthNE + lengthNS > 0) sb.Append('N');
        if (lengthNW + lengthWE + lengthWS > 0) sb.Append('W');
        if (lengthNE + lengthWE + lengthES > 0) sb.Append('E');
        if (lengthNS + lengthWS + lengthES > 0) sb.Append('S');

        return new EmptyRoom();
    }

    private static int Path(Grid mundane, (int Row, int Column) start, (int Row, int Column) end)
    {
        var grid = new Grid(mundane);
        grid[start] = ' ';
        var length = 1;
        var current = new List<(int, int)> { start };
        var directions = new[] { (-1, 0), (0, -1), (0, 1), (1, 0) };

        while (current.Count != 0)
        {
            var next = new List<(int, int)>();
            length++;
            foreach (var (row, column) in current)
            {
                foreach (var (dRow, dColumn) in directions)
                {
                    var (newRow, newColumn) = (row + dRow, column + dColumn);
                    if (newRow < 0 || newRow >= mundane.Height || newColumn < 0 || newColumn >= mundane.Width ||
                        grid[(newRow, newColumn)] != '.')
                        continue;
                    next.Add((newRow, newColumn));
                    grid[newRow, newColumn] = ' ';
                    if ((newRow, newColumn) == end)
                        return length;
                }
            }
            current = next;
        }

        return 0;
    }
}