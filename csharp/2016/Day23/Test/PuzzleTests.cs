using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    private readonly ImmutableList<string> _data = [
        "tgl a",
        "tgl a",
        "tgl a",
        "cpy 1 a",
        "dec a",
        "dec a"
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
        Assert.That(_puzzle.Part1(2), Is.EqualTo(3));
    }

    [Test]
    public void Test2()
    {
        Assert.That(_puzzle.Part2(), Is.EqualTo(-1));
    }

    [Test]
    public void ExampleDay12()
    {
        var puzzle = new Puzzle([
            "inc a",
            "inc a",
            "dec a",
            "jnz a 2",
            "dec a"
        ]);

        Assert.That(puzzle.Part1(41), Is.EqualTo(42));
    }

    [Test]
    public void ProgramCounterIsIncreasedBeforeToggle()
    {
        var puzzle = new Puzzle([
            "tgl a",
            "inc a",
        ]);

        Assert.That(puzzle.Part1(1), Is.EqualTo(0));
    }

    [Test]
    public void RangeCheck()
    {
        var puzzle = new Puzzle([
            "tgl a",
            "inc a",
            "inc a",
            "tgl a",
        ]);

        Assert.That(puzzle.Part1(-1), Is.EqualTo(1));
    }

    [Test]
    public void AllowNegativeLiterals()
    {
        var puzzle = new Puzzle([
            "cpy -1 a"
        ]);

        Assert.That(puzzle.Part1(0), Is.EqualTo(-1));
    }
}
