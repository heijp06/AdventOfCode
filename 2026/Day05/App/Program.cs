using Lib;
using Src;
using System.Diagnostics;

namespace App;

internal static class Program
{
    public static void Main()
    {
        var puzzle = new Puzzle(Input.Rows());

        var stopwatch = Stopwatch.StartNew();
        var part1 = puzzle.Part1();
        stopwatch.Stop();
        Console.WriteLine($"Part 1: {part1} ({stopwatch.ElapsedMilliseconds} ms)");

        stopwatch.Restart();
        var part2 = puzzle.Part2();
        stopwatch.Stop();
        Console.WriteLine($"Part 2: {part2} ({stopwatch.ElapsedMilliseconds} ms)");
    }
}
