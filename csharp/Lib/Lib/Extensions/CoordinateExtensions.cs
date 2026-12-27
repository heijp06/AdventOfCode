namespace Lib.Extensions;

public static class CoordinateExtensions
{
    public static (int Row, int Column) Translate(this (int Row, int Column) pair, (int DeltaRow, int DeltaColumn) amount) =>
        (pair.Row + amount.DeltaRow, pair.Column + amount.DeltaColumn);
    public static (int Row, int Column) Rotate90(this (int Row, int Column) pair) => (-pair.Column, pair.Row);
    public static (int Row, int Column) Rotate180(this (int Row, int Column) pair) => (-pair.Row, -pair.Column);
    public static (int Row, int Column) Rotate270(this (int Row, int Column) pair) => (pair.Column, -pair.Row);
    public static (int Row, int Column) Flip(this (int Row, int Column) pair) => (pair.Column, pair.Row);
    public static (int Row, int Column) Identity(this (int Row, int Column) pair) => (pair.Row, pair.Column);
}
