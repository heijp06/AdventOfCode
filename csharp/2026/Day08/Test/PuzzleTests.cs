using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    private readonly ImmutableList<string> _data = [
        "Seed: abcde",
        "Password start: 60",
        "Password length: 8",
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
        Assert.That(_puzzle.Part1(), Is.EqualTo("dceacbed"));
    }

    [Test]
    public void Test2()
    {
        Assert.That(_puzzle.Part2(), Is.EqualTo("edebcaac"));
    }

    [TestCase(5, 'a')]
    [TestCase(6, 'c')]
    [TestCase(7, 'b')]
    public void Password(int index, char expected)
    {
        var password = new Password("abcde");

        Assert.That(password[index], Is.EqualTo(expected));
    }
}
