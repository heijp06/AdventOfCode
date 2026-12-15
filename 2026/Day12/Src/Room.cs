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
    public long LengthNW { get; private init; }
    public long LengthNE { get; private init; }
    public long LengthNS { get; private init; }
    public long LengthWE { get; private init; }
    public long LengthWS { get; private init; }
    public long LengthES { get; private init; }
    public bool HasNorthOpening => LengthNW + LengthNE + LengthNS > 0;
    public bool HasWestOpening => LengthNW + LengthWE + LengthWS > 0;
    public bool HasEastOpening => LengthNE + LengthWE + LengthES > 0;
    public bool HasSouthOpening => LengthNS + LengthWS + LengthES > 0;
    public int Width => Grid.Width;
    public int Height => Grid.Height;

    public Room Expand(ImmutableDictionary<char, Room> rooms)
    {
        var graph = BuildGraph(rooms);

        var north = (0, Width);
        var west = (Height, 0);
        var east = (Height, 2 * Width);
        var south = (2 * Height, Width);

        return new Room(Name, Grid)
        {
            LengthNW = GetLength(north, west),
            LengthNE = GetLength(north, east),
            LengthNS = GetLength(north, south),
            LengthWE = GetLength(west, east),
            LengthWS = GetLength(west, south),
            LengthES = GetLength(east, south),
        };

        long GetLength((int, int) start, (int, int) end)
        {
            graph.TryGetShortestRoute(start, end, out var length);
            return length;
        }
    }

    private Graph<(int, int), long> BuildGraph(ImmutableDictionary<char, Room> rooms)
    {
        var builder = new Graph<(int, int), long>.Builder();

        for (var row = 0; row < Height; row++)
        {
            for (int column = 0; column < Width; column++)
            {
                var room = GetRoom(row, column);

                // The doors are between the walls, multiply the indexes with 2 to put the walls at even
                // indexes so that the doors can go at the odd indexes.
                var north = (2 * row, 2 * column + 1);
                var west = (2 * row + 1, 2 * column);
                var east = (2 * row + 1, 2 * column + 2);
                var south = (2 * row + 2, 2 * column + 1);
                if (room.LengthNW > 0) builder.AddEdge(north, west, room.LengthNW);
                if (room.LengthNE > 0) builder.AddEdge(north, east, room.LengthNE);
                if (room.LengthNS > 0) builder.AddEdge(north, south, room.LengthNS);
                if (room.LengthWE > 0) builder.AddEdge(west, east, room.LengthWE);
                if (room.LengthWS > 0) builder.AddEdge(west, south, room.LengthWS);
                if (room.LengthES > 0) builder.AddEdge(east, south, room.LengthES);
            }
        }

        var graph = builder.ToGraph();
        return graph;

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