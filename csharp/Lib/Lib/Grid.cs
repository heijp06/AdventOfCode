using Lib.TextWriters;
using System.Collections;
using System.Runtime.InteropServices;

namespace Lib;

public class Grid : IEnumerable<(Coordinate Coordinate, char Char)>
{
    public Grid(IEnumerable<string> rows)
    {
        var width = rows.First().Length;
        var height = rows.Count();
        _matrix = new char[height, width];

        foreach (var (line, row) in rows.Select((row, r) => (row, r)))
            for (int column = 0; column < Width; column++)
                _matrix[row, column] = line[column];
    }

    public Grid(Grid grid)
    {
        _matrix = new char[grid.Height, grid.Width];
        Array.Copy(grid._matrix, _matrix, _matrix.Length);
    }

    public Grid(int height, int width)
    {
        _matrix = new char[height, width];
        MemoryMarshal.CreateSpan(ref _matrix[0, 0], _matrix.Length).Fill('.');
    }

    public int Width => _matrix.GetLength(1);

    public int Height => _matrix.GetLength(0);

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
        writer.WriteLine();
        Iterate((row, column) => writer.Write(
            this[row, column] + (column == Width - 1 ? Environment.NewLine : string.Empty)));
    }

    public void Iterate(Action<int, int> callback)
    {
        for (int row = 0; row < Height; row++)
            for (int column = 0; column < Width; column++)
                callback(row, column);
    }

    public IEnumerator<(Coordinate Coordinate, char Char)> GetEnumerator()
    {
        for (int row = 0; row < Height; row++)
            for (int column = 0; column < Width; column++)
                yield return ((row, column), _matrix[row, column]);
    }

    IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();
}
