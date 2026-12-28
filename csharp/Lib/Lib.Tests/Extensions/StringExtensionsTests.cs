using Lib.Extensions;

namespace Lib.Tests.Extensions;

public class Tests
{
    [TestCase("")]
    [TestCase("abc")]
    [TestCase("1", 1)]
    [TestCase(",1", 1)]
    [TestCase("1,", 1)]
    [TestCase(",1,", 1)]
    [TestCase("1,2", 1, 2)]
    [TestCase("123,456,789", 123, 456, 789)]
    [TestCase("-1", 1)]
    [TestCase(",-1", 1)]
    [TestCase("-1,", 1)]
    [TestCase(",-1,", 1)]
    [TestCase("-1-2", 1, 2)]
    [TestCase("-123-456-789", 123, 456, 789)]
    public void TestInts(string s, params int[] ints)
    {
        Assert.That(s.Ints(), Is.EqualTo(ints));
    }

    [TestCase("-1", -1)]
    [TestCase(",-1", -1)]
    [TestCase("-1,", -1)]
    [TestCase(",-1,", -1)]
    [TestCase("-1-2", -1, -2)]
    [TestCase("-123-456-789", -123, -456, -789)]
    [TestCase("- 1", 1)]
    public void TestNegativeInts(string s, params int[] ints)
    {
        Assert.That(s.Ints(true), Is.EqualTo(ints));
    }
}
