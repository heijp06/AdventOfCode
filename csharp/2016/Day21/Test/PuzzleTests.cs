using Bogus;
using Src;
using Src.Instructions;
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
        var faker = new Faker();
        var password = new string([.. faker.Random.Shuffle("abcdefgh")]);

        Assert.That(_puzzle.Part2(_puzzle.Part1(password)), Is.EqualTo(password));
    }

    [TestCase("abcdefgh", "bcdefgha")]
    [TestCase("habcdefg", "abcdefgh")]
    [TestCase("ghabcdef", "efghabcd")]
    [TestCase("fghabcde", "habcdefg")]
    [TestCase("efghabcd", "defghabc")]
    [TestCase("defghabc", "ghabcdef")]
    [TestCase("cdefghab", "cdefghab")]
    [TestCase("bcdefgha", "fghabcde")]
    public void UnscrambleRotateOnPosition(string scrambled, string expected)
    {
        var instruction = new RotateBasedOnPosition('a');
        var actual = instruction.Unscramble(scrambled);

        Assert.That(actual, Is.EqualTo(expected));
    }
}
