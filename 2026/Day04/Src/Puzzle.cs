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
                var count = Enumerable
                        .Range(0, (barcode.Length - start - 1) / length + 1)
                        .Select(i => barcode[start + i * length])
                        .Distinct()
                        .Count(c => c != '?');

                if (count > 1)
                {
                    correct = false;
                    break;
                }
            }
            if (correct)
                return length;
        }
        return barcode.Length;
    }
}
