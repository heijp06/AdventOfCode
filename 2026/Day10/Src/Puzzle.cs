using Lib;
using Lib.TextWriters;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public long Part1()
    {
        var grids = Parse();

        var result = 1L;

        foreach (var grid in grids)
        {
            result *= Solve1(grid);
        }

        return result;
    }

    public long Part2()
    {
        // 856400160: Too high.
        // 839882688: Too high.
        var grids = Parse();

        var result = 1L;

        var writer = new ConsoleAndDebugWriter();
        foreach (var grid in grids)
        {
            var steps = Solve2(grid);
            writer.WriteLine(steps);
            result *= steps;
        }

        return result;
    }

    private static long Solve2(Grid grid)
    {
        ImmutableList<Robot> robots = [.. grid
            .Find('@')
            .Zip(grid.Find('S'), (position, shelter) => new Robot(position, shelter))];
        var lookup = grid.GetDistances([.. robots.Select(r => r.Shelter)]);
        var group = new Group(robots, lookup, string.Empty);
        var queue = new PriorityQueue<(int, Group), int>();
        queue.Enqueue((0, group), group.MinSteps);
        var seen = new Dictionary<Group, long>(new GroupComparer()) { { group, 0 } };
        ImmutableList<((int, int), char)> directions =
            [((-1, 0), 'U'), ((0, 1), 'R'), ((1, 0), 'D'), ((0, -1), 'L')];
        var minSteps = int.MaxValue;

        while (queue.Count > 0)
        {
            (var steps, group) = queue.Dequeue();
            if (steps + group.MinSteps >= minSteps)
                return minSteps;
            if (group.MinSteps == 0)
            {
                var writer = new ConsoleAndDebugWriter();
                writer.WriteLine(group.Commands);
                minSteps = Math.Min(minSteps, steps);
                continue;
            }
            foreach (var (direction, command) in directions)
            {
                var newGroup = group.Move(grid, direction, command);
                if (!seen.TryGetValue(newGroup, out var otherSteps) || otherSteps > steps + 1)
                {
                    queue.Enqueue((steps + 1, newGroup), newGroup.MinSteps + steps + 1);
                    seen[newGroup] = steps + 1;
                }
            }
        }

        return minSteps;
    }

    private long Solve1(Grid grid)
    {
        return grid.Find('@').Sum(r => Solve1(grid, r.Item1, r.Item2));
    }

    private long Solve1(Grid grid, int row, int column)
    {
        var current = ImmutableList.Create((row, column));
        ImmutableList<(int, int)> directions = [(-1, 0), (1, 0), (0, -1), (0, 1)];

        var steps = new int[grid.Height, grid.Width];
        steps[row, column] = 1;

        while (true)
        {
            var next = ImmutableList<(int, int)>.Empty;
            foreach (var (row1, column1) in current)
            {
                var s = steps[row1, column1];
                foreach (var (dRow, dColumn) in directions)
                {
                    var (row2, column2) = (row1 + dRow, column1 + dColumn);
                    var tile = grid[(row2, column2)];
                    if (tile == 'S')
                        return s;
                    if (steps[row2, column2] > 0 || tile == '#')
                        continue;
                    next = next.Add((row2, column2));
                    steps[row2, column2] = s + 1;
                }
            }
            current = next;
        }
    }

    private ImmutableList<Grid> Parse()
    {
        var grids = ImmutableList<Grid>.Empty;
        var start = 0;

        for (int i = 0; i < rows.Count; i++)
        {
            if (string.IsNullOrWhiteSpace(rows[i]))
            {
                grids = grids.Add(new Grid(rows.GetRange(start, i - start)));
                start = i + 1;
            }
        }

        grids = grids.Add(new Grid(rows.GetRange(start, rows.Count - start)));

        return grids;
    }

    private class GroupComparer : IEqualityComparer<Group>
    {
        public bool Equals(Group? x, Group? y)
        {
            if (ReferenceEquals(x, y)) return true;
            if (x == null || y == null) return false;
            return x.Robots.Select(r => r.Position).Order()
                .Zip(y.Robots.Select(r => r.Position).Order())
                .All(tuple => tuple.First == tuple.Second);
        }

        public int GetHashCode([DisallowNull] Group group)
        {
            return group.Robots
                .Select(r => r.Position)
                .Order()
                .Select(r => r.GetHashCode())
                .Aggregate(HashCode.Combine);
        }
    }
}
