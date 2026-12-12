using Lib;
using System.Diagnostics;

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
        Debug.Assert(mundane.Width == mundane.Height);
        Debug.Assert(mundane.Width % 2 == 1);

        var mid = mundane.Width / 2;
        var full = mundane.Width - 1;

        var north = (0, mid);
        var west = (mid, 0);
        var east = (mid, full);
        var south = (full, mid);

        var lengthNW = Path(mundane, north, west);
        var lengthNE = Path(mundane, north, east);
        var lengthNS = Path(mundane, north, south);
        var lengthWE = Path(mundane, west, west);
        var lengthWS = Path(mundane, west, west);
        var lengthSE = Path(mundane, east, west);

        return new EmptyRoom();
    }

    private static int Path(Grid mundane, (int Row, int Column) start, (int Row, int Column) end)
    {
        var lengths = new int[mundane.Height, mundane.Width];
        var current = new List<(int, int)> { start };
        var directions = new[] { (-1, 0), (0, -1), (0, 1), (1, 0) };

        while (current.Count != 0)
        {
            var next = new List<(int, int)>();
            foreach (var (row, column) in current)
            {
                var length = lengths[row, column];
                foreach (var (dRow, dColumn) in directions)
                {
                    var (newRow, newColumn) = (row + dRow, column + dColumn);
                    if (newRow < 0 || newRow >= mundane.Height || newColumn < 0 || newColumn >= mundane.Width ||
                        mundane[(newRow, newColumn)] != '.' || lengths[newRow, newColumn] != 0)
                        continue;
                    lengths[newRow, newColumn] = length + 1;
                    next.Add((newRow, newColumn));
                    if ((newRow, newColumn) == end)
                        return lengths[newRow, newColumn];
                }
            }
            current = next;
        }

        return 0;
    }
}