using Src;

namespace Test;

public class PuzzleTests
{
    [TestCase("roygbv", 11)]
    [TestCase("vbgyor", 30)]
    [TestCase("vvvvvv", 35)]
    public void Test1(string input, int expected)
    {
        var puzzle = new Puzzle([input]);
        Assert.That(puzzle.Part1(), Is.EqualTo(expected));
    }

    [TestCase("rvvvbg", 33)]
    [TestCase("groovyyoyo", 55)]
    [TestCase("roygbvroygbvroygbv", 103)]
    [TestCase("r", 6)]
    [TestCase("v", 5)]
    [TestCase("b", 4)]
    [TestCase("g", 3)]
    [TestCase("y", 2)]
    [TestCase("o", 1)]
    [TestCase("", 0)]
    public void Test2(string input, int expected)
    {
        var puzzle = new Puzzle([input]);
        Assert.That(puzzle.Part2(), Is.EqualTo(expected));
    }
}