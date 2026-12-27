using Lib;
using Src;

namespace App;

internal static class Program
{
    public static void Main()
    {
        var puzzle = new Puzzle(Input.Rows());

        Console.WriteLine($"Part 1: {puzzle.Part1()}");
        Console.WriteLine($"Part 2: {puzzle.Part2()}");
    }
}
