using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    private static readonly ImmutableList<(ImmutableList<string>, int)> Data = [
        ([
            "...#..",
            "......",
            "F...F.",
            "L..7..",
            "......",
            "...#.."], 290521),
        ([
            "F-7",
            "|#|",
            "L-J"], 50104),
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
            ".........."] , 1853455)
    ];

    [TestCaseSource(nameof(Data))]
    public void Test1((ImmutableList<string>, int) data)
    {
        var (rows, expected) = data;
        var puzzle = new Puzzle(rows);
        Assert.That(puzzle.Part1(), Is.EqualTo(expected));
    }

    [Test]
    public void Test2()
    {
        Assert.Inconclusive();
    }
}
