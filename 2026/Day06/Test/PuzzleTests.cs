using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    private readonly ImmutableList<string> _data = [
        "7-8",
        "6-9,8",
        "1-4,6",
        "5-7,6,2",
        "9-2,4",
        "3-1",
        "8-3"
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
        Assert.That(_puzzle.Part1(), Is.EqualTo(6));
    }

    [Test]
    public void Test2()
    {
        var locations = new Locations
        {
            ID1 = (11, 20),
            ID2 = (10, 22),
            ID3 = (12, 20),
            Unknown = 7
        };

        Assert.That(_puzzle.Part2(locations), Is.EqualTo("12,22"));
    }
}
