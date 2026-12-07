using System.Collections.Immutable;

namespace Src;

public class Instructions
{
    private readonly ImmutableList<string> _rows;
    private readonly ImmutableDictionary<string, ImmutableList<string>> _equalLocations;

    public Instructions(ImmutableList<string> rows)
    {
        _rows = rows;
        _equalLocations = [];
        foreach (var group in rows
            .Select(row => row.Split(" is "))
            .GroupBy(parts => parts[1]))
        {
            var newLocations = group.Select(parts => parts[0]).ToImmutableList();
            var existingLocation = newLocations.FirstOrDefault(l => _equalLocations.ContainsKey(l));
            var allLocations = existingLocation == null
                ? newLocations
                : _equalLocations[existingLocation].AddRange(newLocations).Distinct().ToImmutableList();
            foreach (var location in allLocations)
                _equalLocations = _equalLocations.SetItem(location, allLocations);
        }
    }

    public (int, int) Get(string item)
    {
        var values = new Dictionary<string, (int, int)>();
        var current = _rows.Select(row => row.Split(" ")).ToImmutableList();

        while (true)
        {
            ImmutableList<string[]> next = [];
            foreach (var parts in current.Where(parts => !values.ContainsKey(parts[0])))
            {
                switch (parts[2])
                {
                    case "at":
                        var coordinate = GetCoordinate(parts[3]);
                        foreach (var location in _equalLocations[parts[0]])
                            values[location] = coordinate;
                        continue;
                    case "between":
                        if (values.TryGetValue(parts[3], out (int, int) value1) &&
                            values.TryGetValue(parts[5], out (int, int) value2))
                        {
                            var (row1, column1) = value1;
                            var (row2, column2) = value2;
                            coordinate = ((row1 + row2) / 2, (column1 + column2) / 2);
                            foreach (var location in _equalLocations[parts[0]])
                                values[location] = coordinate;
                            continue;
                        }
                        break;
                    default:
                        if (values.TryGetValue(parts[4], out (int, int) value))
                        {
                            var (row1, column1) = value;
                            var (row2, column2) = GetCoordinate(parts[2]);
                            coordinate = (row1 + row2, column1 + column2);
                            foreach (var location in _equalLocations[parts[0]])
                                values[location] = coordinate;
                            continue;
                        }
                        break;
                }
                next = next.Add(parts);
            }
            if (values.TryGetValue(item, out (int, int) result))
                return result;
            current = next;
        }
    }

    private static (int, int) GetCoordinate(string part)
    {
        var coordinates = part.Split(",");
        return (Convert.ToInt32(coordinates[0]), Convert.ToInt32(coordinates[1]));
    }
}