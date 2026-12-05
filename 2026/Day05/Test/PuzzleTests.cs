using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    private readonly ImmutableList<string> _data = ["[9] [*9] [/2] [1->9] [oct] [bksp]"];
    private Puzzle _puzzle;

    [SetUp]
    public void Setup()
    {
        _puzzle = new Puzzle(_data);
    }

    [Test]
    public void Test1()
    {
        Assert.That(_puzzle.Part1(), Is.EqualTo(4268));
    }

    [Test]
    public void Test2()
    {
        Assert.That(_puzzle.Part2(), Is.EqualTo(-1));
    }

    [Test]
    public void TestNineOctBksp()
    {
        var display = Display.Instance.Append('9').Octal().Backspace();

        Assert.That(display.Value, Is.EqualTo(1));
    }
}
