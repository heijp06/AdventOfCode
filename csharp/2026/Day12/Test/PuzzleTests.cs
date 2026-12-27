using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    private Puzzle _puzzle;

    [SetUp]
    public void Setup()
    {
        _puzzle = new Puzzle(_data);
    }

    [TestCase(0, 40)]
    [TestCase(8, 19472200)]
    public void Test1(int numberOfRecursions, int expected)
    {
        Assert.That(_puzzle.Part1(numberOfRecursions), Is.EqualTo(expected));
    }

    [Test]
    public void Test2()
    {
        Assert.That(_puzzle.Part2(), Is.EqualTo(-1));
    }

    private readonly ImmutableList<string> _data = [
        @"Room ""T"":",
        @"",
        @"92tt9",
        @"2929t",
        @"TTt2T",
        @"ttt29",
        @"99t9t",
        @"",
        @"##.##",
        @"##..#",
        @"..#..",
        @"#...#",
        @"##.##",
        @"",
        @"",
        @"Room ""t"":",
        @"",
        @"t9tt9",
        @"9t2tt",
        @"t9t9t",
        @"tt22t",
        @"9tt29",
        @"",
        @"##.##",
        @"##..#",
        @"..#..",
        @"#..##",
        @"##.##",
        @"",
        @"",
        @"Room ""9"":",
        @"",
        @"92229",
        @"ttt9t",
        @"t2ttt",
        @"t9t29",
        @"9tt9t",
        @"",
        @"##.##",
        @"###.#",
        @"..#..",
        @"#.###",
        @"##.##",
        @"",
        @"",
        @"Room ""2"":",
        @"",
        @"92299",
        @"222t2",
        @"222t2",
        @"9t222",
        @"29229",
        @"",
        @"##.##",
        @"#..##",
        @"..#..",
        @"##..#",
        @"##.##"
    ];
}
