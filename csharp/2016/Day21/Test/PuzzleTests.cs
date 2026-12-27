using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    private readonly ImmutableList<string> _data = [
        "swap position 4 with position 0",
        "swap letter d with letter b",
        "reverse positions 0 through 4",
        "rotate left 1 step",
        "move position 1 to position 4",
        "move position 3 to position 0",
        "rotate based on position of letter b",
        "rotate based on position of letter d"
    ];

    private Puzzle _puzzle;

    [SetUp]
    public void Setup()
    {
        _puzzle = new Puzzle(_data);
    }

    [Test]
    public void Test1()
    {
        Assert.That(_puzzle.Part1("abcde"), Is.EqualTo("decab"));
    }

    [Test]
    public void Test2()
    {
        Assert.That(_puzzle.Part2("decab"), Is.EqualTo("abcde"));
    }
}
