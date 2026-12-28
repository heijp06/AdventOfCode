using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    private readonly ImmutableList<string> _data = [
        "###########",
        "#0.1.....2#",
        "#.#######.#",
        "#4.......3#",
        "###########"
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
        Assert.That(_puzzle.Part1(), Is.EqualTo(14));
    }

    [Test]
    public void Test2()
    {
        Assert.That(_puzzle.Part2(), Is.EqualTo(-1));
    }
}
