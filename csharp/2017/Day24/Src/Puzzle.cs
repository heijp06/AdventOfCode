using Lib.Extensions;
using System.Collections.Immutable;

using TupleLookup =
    System.Collections.Immutable.ImmutableDictionary<int, System.Collections.Immutable.ImmutableArray<(int, int)>>;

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
        var tuples = Parse();

        var current = new List<(int, (int, int), TupleLookup)> { (0, (0, 0), tuples) };
        var next = new List<(int, (int, int), TupleLookup)>();
        var best = (-1, -1, -1);

        while (current.Count > 0)
        {
            foreach (var (port, (length, strength), rest) in current)
            {
                if (!rest.TryGetValue(port, out var components))
                {
                    var (longest, strongestLongest, strongestOverall) = best;
                    strongestOverall = Math.Max(strongestOverall, strength);
                    if (length > longest)
                        best = (length, strength, strongestOverall);
                    else if (length == longest)
                        best = (longest, Math.Max(strongestLongest, strength), strongestOverall);
                    else
                        best = (longest, strongestLongest, strongestOverall);
                    continue;
                }

                foreach (var (port1, port2) in components)
                {
                    if (port1 != port2)
                    {
                        var newComponents = components.Remove((port1, port2));
                        var newRest = newComponents.Length > 0
                            ? rest.SetItem(port1, newComponents)
                            : rest.Remove(port1);
                        newComponents = rest[port2].Remove((port2, port1));
                        newRest = newComponents.Length > 0
                            ? newRest.SetItem(port2, newComponents)
                            : newRest.Remove(port2);
                        next.Add((port2, (length + 1, strength + port1 + port2), newRest));
                    }
                    else
                    {
                        var newComponents = components.Remove((port1, port1));
                        var newRest = newComponents.Length > 0
                            ? rest.SetItem(port1, newComponents)
                            : rest.Remove(port1);
                        next.Add((port1, (length + 1, strength + 2 * port1), newRest));
                    }
                }
            }

            (current, next) = (next, current);
            next.Clear();
        }

        var (_, result2, result1) = best;

        return part1 ? result1 : result2;
    }

    private TupleLookup Parse()
    {
        var dict = new Dictionary<int, ImmutableArray<(int Port1, int Port2)>>();
        foreach (var row in rows)
        {
            var ints = row.Ints();
            var (port1, port2) = (ints.First(), ints.Last());
            if (!dict.TryGetValue(port1, out var list))
                list = [];
            dict[port1] = [(port1, port2), .. list];
            if (port1 != port2)
            {
                if (!dict.TryGetValue(port2, out list))
                    list = [];
                dict[port2] = [(port2, port1), .. list];
            }
        }
        return dict.ToImmutableDictionary();
    }
}
