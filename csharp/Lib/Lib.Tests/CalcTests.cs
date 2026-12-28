namespace Lib.Tests;

[TestFixture]
internal class CalcTests
{
    [TestCase(0, 1)]
    [TestCase(1, 1)]
    [TestCase(2, 2)]
    [TestCase(3, 6)]
    [TestCase(4, 24)]
    [TestCase(5, 120)]
    [TestCase(6, 720)]
    public void Faculty(int number, int expected)
    {
        Assert.That(Calc.Faculty(number), Is.EqualTo(expected));
    }
}
