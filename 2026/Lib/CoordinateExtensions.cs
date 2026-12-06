namespace Lib;

public static class CoordinateExtensions
{
    public static (int, int) Translate(this (int Row, int Column) pair, (int DeltaRow, int DeltaColumn) amount) =>
        (pair.Row + amount.DeltaRow, pair.Column + amount.DeltaColumn);
    public static (int, int) Rotate90(this (int Row, int Column) pair) => (-pair.Column, pair.Row);
    public static (int, int) Rotate180(this (int Row, int Column) pair) => (-pair.Row, -pair.Column);
    public static (int, int) Rotate270(this (int Row, int Column) pair) => (pair.Column, -pair.Row);
    public static (int, int) Flip(this (int Row, int Column) pair) => (pair.Column, pair.Row);
    public static (int, int) Identity(this (int Row, int Column) pair) => (pair.Row, pair.Column);
}
