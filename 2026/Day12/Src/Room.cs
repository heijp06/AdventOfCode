using Lib;
using Lib.Graphs;
using System.Collections.Immutable;

namespace Src;

public class Room // Haha!
{
    private Room(char name, Grid grid)
    {
        Name = name;
        Grid = grid;
    }

    public char Name { get; }
    public Grid Grid { get; }
    public int LengthNW { get; private init; }
    public int LengthNE { get; private init; }
    public int LengthNS { get; private init; }
    public int LengthWE { get; private init; }
    public int LengthWS { get; private init; }
    public int LengthES { get; private init; }
    public bool HasNorthOpening => LengthNW + LengthNE + LengthNS > 0;
    public bool HasWestOpening => LengthNW + LengthWE + LengthWS > 0;
    public bool HasEastOpening => LengthNE + LengthWE + LengthES > 0;
    public bool HasSouthOpening => LengthNS + LengthWS + LengthES > 0;
    public int Width => Grid.Width;
    public int Height => Grid.Height;

    public Room Expand(ImmutableDictionary<char, Room> rooms)
    {
        var builder = new Graph<(int, int, char), long>.Builder();

        for (var row = 0; row < Height; row++)
        {
            for (int column = 0; column < Width; column++)
            {
                var room = GetRoom(row, column);

                var north = (row, column, 'N');
                var west = (row, column, 'W');
                var east = (row, column, 'E');
                var south = (row, column, 'S');
                if (room.LengthNW > 0) builder.AddEdge(north, west, room.LengthNW);
                if (room.LengthNE > 0) builder.AddEdge(north, east, room.LengthNE);
                if (room.LengthNS > 0) builder.AddEdge(north, south, room.LengthNS);
                if (room.LengthWE > 0) builder.AddEdge(west, east, room.LengthWE);
                if (room.LengthWS > 0) builder.AddEdge(west, south, room.LengthWS);
                if (room.LengthES > 0) builder.AddEdge(east, south, room.LengthES);

                if (row > 0 && HasNorthOpening && GetRoom(row - 1, column).HasSouthOpening)
                    builder.AddEdge(north, (row - 1, column, 'S'));
                if (column > 0 && HasWestOpening && GetRoom(row, column - 1).HasWestOpening)
                    builder.AddEdge(west, (row, column - 1, 'E'));
            }
        }

        var graph = builder.ToGraph();
        _ = graph;

        return this; // return that!!! (that room).

        Room GetRoom(int row, int column) => rooms[Grid[row, column]];
    }


    public static Room Create(char name, Grid recursive, Grid mundane)
    {
        var middle = mundane.Width / 2;
        var end = mundane.Width - 1;

        var north = (0, middle);
        var west = (middle, 0);
        var east = (middle, end);
        var south = (end, middle);

        Room room = new(name, recursive)
        {
            LengthNW = Path(mundane, north, west),
            LengthNE = Path(mundane, north, east),
            LengthNS = Path(mundane, north, south),
            LengthWE = Path(mundane, west, east),
            LengthWS = Path(mundane, west, south),
            LengthES = Path(mundane, east, south),
        };

        return room;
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

    public override string ToString() => $"Room \"{Name}\"";
}