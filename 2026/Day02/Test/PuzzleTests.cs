using Src;
using System.Collections.Immutable;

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

  [Test]
  public void Test2()
  {
  }
}
