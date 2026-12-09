using Lib.TextWriters;

namespace Lib;

public class Grid
{
    public Grid(IEnumerable<string> rows)
    {
        Width = rows.First().Length;
        Height = rows.Count();
        _matrix = new char[Height, Width];

        foreach (var (line, row) in rows.Select((row, r) => (row, r)))
            for (int column = 0; column < Width; column++)
                _matrix[row, column] = line[column];
    }

    public int Width { get; }

    public int Height { get; }

    private readonly char[,] _matrix;

    public IEnumerable<(int, int)> Find(char c)
    {
        for (int row = 0; row < Height; row++)
            for (int column = 0; column < Width; column++)
                if (_matrix[row, column] == c)
                    yield return (row, column);
    }

    public bool OnGrid((int Row, int Column) tuple)
    {
        var (row, column) = tuple;
        return row >= 0 && row < Height && column >= 0 && column < Width;
    }

    public char this[(int Row, int Column) tuple]
    {
        get => _matrix[tuple.Row, tuple.Column];
        set => _matrix[tuple.Row, tuple.Column] = value;
    }

    public char this[int row, int column]
    {
        get => _matrix[row, column];
        set => _matrix[row, column] = value;
    }

    public void Dump()
    {
        var writer = new ConsoleAndDebugWriter();
        Iterate((row, column) => writer.Write(
            this[row, column] + (column == Width - 1 ? Environment.NewLine : string.Empty)));
    }

    public void Iterate(Action<int, int> callback)
    {
        for (int row = 0; row < Height; row++)
            for (int column = 0; column < Width; column++)
                callback(row, column);
    }
}
