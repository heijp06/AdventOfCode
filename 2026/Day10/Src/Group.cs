using Lib;
using System.Collections.Immutable;

namespace Src;

public sealed record Group(ImmutableList<Robot> Robots, int[,] Lookup)
{
    public int MinSteps => Robots.Max(r => Lookup[r.Position.Row, r.Position.Column]);

    public bool Equals(Group? other)
    {
        if (other == null) return false;
        if (ReferenceEquals(this, other)) return true;
        return Robots.SequenceEqual(other.Robots);
    }

    public override int GetHashCode() =>
        Robots.Aggregate(0, (acc, r) => HashCode.Combine(acc, r.GetHashCode()));

    public Group Move(Grid grid, (int, int) direction) =>
        new([.. Robots.Select(robot => robot.Move(grid, direction))], Lookup);

    public override string ToString()
    {
        return string.Join(" ", Robots.Select(robot => robot));
    }
}
