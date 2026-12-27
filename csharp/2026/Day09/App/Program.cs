using Lib;
using Src;
using System.Diagnostics;

namespace App;

internal static class Program
{
    public static void Main()
    {
        var puzzle = new Puzzle(Input.Rows());

        DoPart(1, puzzle.Part1);
        DoPart(2, puzzle.Part2);
    }

    private static void DoPart<T>(int part, Func<T> solution)
    {
        var stopwatch = Stopwatch.StartNew();
        var result = solution();
        stopwatch.Stop();
        Console.WriteLine($"Part {part}: {result} ({stopwatch.ElapsedMilliseconds} ms)");
    }
}
