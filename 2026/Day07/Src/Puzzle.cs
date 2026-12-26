using Lib;
using Lib.Equations;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public string Part1()
    {
        return Solve("SHOVEL");
    }

    public string Part2()
    {
        return Solve("X");
    }

    private string Solve(string needle)
    {
        var builder = new LinearSystem<long, string, Coordinate>
            .Builder();

        //foreach (var row in rows)
        //foreach (var row in rows
        //    .Where(r => r.Contains(" at "))
        //    .Concat(rows.Where(r => !r.Contains(" at ") && !r.Contains(" between ")))
        //    .Concat(rows.Where(r => r.Contains(" between "))))
        foreach (var row in rows
            .Where(r => r.Contains(" between "))
            .Concat(rows.Where(r => !r.Contains(" at ") && !r.Contains(" between ")))
            .Concat(rows.Where(r => r.Contains(" at "))))
        {
            var parts = row.Split(' ');
            var longs = row.Longs(true).ToImmutableList();
            switch (parts[2])
            {
                case "at":
                    builder.AddEquation([(1, parts[0])], (longs[0], longs[1]));
                    break;
                case "between":
                    builder.AddEquation([(2, parts[0]), (-1, parts[3]), (-1, parts[5])], (0, 0));
                    break;
                default:
                    builder.AddEquation([(1, parts[0]), (-1, parts[4])], (longs[0], longs[1]));
                    break;
            }
        }

        var haystack = builder
            .Build()
            .GaussianElimination();

        var where = haystack[needle];

        return $"{where.Row},{where.Column}";
    }
}
