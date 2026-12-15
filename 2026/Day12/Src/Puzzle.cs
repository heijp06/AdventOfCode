using Lib;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public long Part1(int numberOfRecursions = 8)
    {
        var current = Parse().ToImmutableDictionary(room => room.Name);
        var next = new List<Room>(current.Count);

        for (var i = 0; i <= numberOfRecursions; i++)
        {
            foreach (var room in current.Values)
            {
                next.Add(room.Expand(current));
            }
            current = next.ToImmutableDictionary(room => room.Name);
            next.Clear();
        }

        return current['T'].LengthWE - 1;
    }

    public long Part2()
    {
        return -1;
    }

    private ImmutableList<Room> Parse()
    {
        var state = 0;
        var mundane = new List<string>();
        var recursive = new List<string>();
        var name = ' ';
        var rooms = new List<Room>();

        foreach (var row in rows)
        {
            if (string.IsNullOrEmpty(row))
            {
                state++;
                if (state == 4)
                {
                    state = 0;
                    rooms.Add(Room.Create(name, new Grid(recursive), new Grid(mundane)));
                    recursive.Clear();
                    mundane.Clear();
                }
                continue;
            }

            switch (state)
            {
                case 0:
                    name = row[6];
                    break;
                case 1:
                    recursive.Add(row);
                    break;
                case 2:
                    mundane.Add(row);
                    break;
                default:
                    throw new InvalidOperationException();
            }
        }

        rooms.Add(Room.Create(name, new Grid(recursive), new Grid(mundane)));

        return [.. rooms];
    }
}
