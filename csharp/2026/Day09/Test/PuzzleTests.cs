using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    private static readonly ImmutableList<(ImmutableList<string>, int, int)> Data = [
        ([
            "...#..",
            "......",
            "F...F.",
            "L..7..",
            "......",
            "...#.."], 290521, 662985),
        ([
            "F-7",
            "|#|",
            "L-J"], 50104, 50104),
        ([
            "..........",
            ".|.F..|...",
            "..|....-..",
            "...L.F-..J",
            "L...#...-.",
            ".....-...|",
            "..7#L..|..",
            "|.........",
            "..||..-.-.",
            ".........."] , 1853455, 2663193)
    ];

    [TestCaseSource(nameof(Data))]
    public void Test1((ImmutableList<string>, int, int) data)
    {
        var (rows, expected, _) = data;
        var puzzle = new Puzzle(rows);
        Assert.That(puzzle.Part1(), Is.EqualTo(expected));
    }

    [TestCaseSource(nameof(Data))]
    public void Test2((ImmutableList<string>, int, int) data)
    {
        var (rows, _, expected) = data;
        var puzzle = new Puzzle(rows);
        Assert.That(puzzle.Part2(), Is.EqualTo(expected));
    }
}
