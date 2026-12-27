using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    [Test]
    public void Test1()
    {
        ImmutableList<string> data = [
            "rgbrgbrgbr",
            "?rv",
            "o??v???y",
            "??bg?v??",
            "??b?????",
            "???",
        ];
        var puzzle = new Puzzle(data);

        Assert.That(puzzle.Part1(), Is.EqualTo(16));
    }

    [Test]
    public void Test2()
    {
        var puzzle = new Puzzle([
            "rro??",
            "?g",
            "?g???",
            "??r?????",
            "??g?",
            "??",
            "yy?v?o",
            "???v",
            "b?g??",
            "?y??v?or",
            "????r?o",
            "??",
            "?????",
            "?r??v?r",
        ]);

        Assert.That(puzzle.Part2(), Is.EqualTo(16));
    }
}
