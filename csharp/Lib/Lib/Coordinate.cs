using System.Numerics;

namespace Lib;

public record Coordinate(long Row, long Column) : IAdditionOperators<Coordinate, Coordinate, Coordinate>,
                                                  ISubtractionOperators<Coordinate, Coordinate, Coordinate>,
                                                  IMultiplyOperators<Coordinate, long, Coordinate>,
                                                  IDivisionOperators<Coordinate, long, Coordinate>,
                                                  IComparable<Coordinate>
{
    public static Coordinate operator +(Coordinate left, Coordinate right) =>
        (left.Row + right.Row, left.Column + right.Column);
    public static Coordinate operator -(Coordinate coordinate) =>
        (-coordinate.Row, -coordinate.Column);
    public static Coordinate operator -(Coordinate left, Coordinate right) =>
        (left.Row - right.Row, left.Column - right.Column);
    public static Coordinate operator *(Coordinate coordinate, long number) =>
        (coordinate.Row * number, coordinate.Column * number);
    public static Coordinate operator /(Coordinate coordinate, long number) =>
        (coordinate.Row / number, coordinate.Column / number);
    public static implicit operator Coordinate((long Row, long Column) tuple) => new(tuple.Row, tuple.Column);
    public override string ToString() => $"({Row}, {Column})";
    public int CompareTo(Coordinate? other)
    {
        if (other == null)
            return 1;
        var compareRow = Row.CompareTo(other.Row);
        return compareRow != 0 ? compareRow : Column.CompareTo(other.Column);
    }
}