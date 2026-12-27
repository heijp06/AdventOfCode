using Lib;

namespace Src;

public record Robot((int Row, int Column) Position, (int Row, int Column) Shelter)
{
    public Robot Move(Grid grid, (int dRow, int dColumn) direction)
    {
        var (row, column) = (Position.Row + direction.dRow, Position.Column + direction.dColumn);
        return grid[(row, column)] == '#' ? this : this with { Position = (row, column) };
    }

    public override string ToString()
    {
        return $"{Position.Row},{Position.Column}";
    }
}
