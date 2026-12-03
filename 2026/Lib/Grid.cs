using System.Collections.Immutable;

namespace Lib;

public class Grid
{
    private readonly ImmutableList<string> _rows;

    public Grid(IEnumerable<string> rows)
    {
        _rows = [.. rows];
    }

    public int Width => _rows[0].Length;

    public int Height => _rows.Count;

    public IEnumerable<(int, int)> Find(char c)
    {
        for (int row = 0; row < Height; row++)
        {
            var line = _rows[row];
            for (int column = 0; column < Width; column++)
            {
                if (line[column] == c)
                {
                    yield return (row, column);
                }
            }
        }
    }

    public bool OnGrid((int Row, int Column) tuple)
    {
        var (row, column) = tuple;
        return row >= 0 && row < Height && column >= 0 && column < Width;
    }

    public char this[(int Row, int Column) tuple] => _rows[tuple.Row][tuple.Column];
}
