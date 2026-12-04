using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        return rows.Sum(SolveOne);
    }

    public int Part2()
    {
        return SolveOne(string.Concat(rows));
    }

    private static int SolveOne(string barcode)
    {
        for (var length = 1; length < barcode.Length; length++)
        {
            var correct = true;
            for (var start = 0; start < length; start++)
            {
                var color = '?';
                for (var i = start; i < barcode.Length; i += length)
                {
                    if (barcode[i] == '?')
                        continue;

                    if (color == '?')
                    {
                        color = barcode[i];
                        continue;
                    }

                    if (color != barcode[i])
                    {
                        correct = false;
                        break;
                    }
                }

                if (!correct)
                    break;
            }
            if (correct)
                return length;
        }

        return barcode.Length;
    }
}
