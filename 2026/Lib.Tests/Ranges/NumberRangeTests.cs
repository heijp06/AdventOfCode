using Lib.Ranges;
using System.Collections.Immutable;

namespace Lib.Tests.Ranges;

internal class NumberRangeTests
{
    [TestCase(5, 10, 15)]
    [TestCase(-5, 0, 5)]
    public void Offset(int offset, int expectedStart, int expectedEnd)
    {
        var range = NumberRange.FromPair(5, 10);
        var newRange = range.ApplyOffset(offset);

        using (Assert.EnterMultipleScope())
        {
            Assert.That(newRange.Start, Is.EqualTo(expectedStart));
            Assert.That(newRange.End, Is.EqualTo(expectedEnd));
        }
    }

    [TestCase(5, 10, -10, -5)]
    [TestCase(-10, -5, 5, 10)]
    public void Negate(long start, long end, long negatedStart, long negatedEnd)
    {
        var range = NumberRange.FromPair(start, end).Negate();

        Assert.That(range.Start, Is.EqualTo(negatedStart));
        Assert.That(range.End, Is.EqualTo(negatedEnd));
    }

    [Test]
    public void StartMustNotExceedEnd()
    {
        Assert.That(() => NumberRange.FromPair(5, -5), Throws.ArgumentException);
    }

    private static readonly ImmutableList<(long, (NumberRange, NumberRange))> SplitBeforeCases =
        [
            (0, (NumberRange.Empty, (0, 10))),
            (1, (0, (1, 10))),
            (5, ((0, 4), (5, 10))),
            (10, ((0, 9), 10)),
            (11, ((0, 10), NumberRange.Empty)),
        ];

    [TestCaseSource(nameof(SplitBeforeCases))]
    public void SplitBefore((long, (NumberRange, NumberRange)) testCase)
    {
        var (where, expected) = testCase;
        var actual = NumberRange.FromPair(0, 10).SplitBefore(where);

        Assert.That(actual, Is.EqualTo(expected));
    }

    private static readonly ImmutableList<(long, (NumberRange, NumberRange))> SplitAfterCases =
        [
            (-1, (NumberRange.Empty, (0, 10))),
            (0, (0, (1, 10))),
            (4, ((0, 4), (5, 10))),
            (9, ((0, 9), 10)),
            (10, ((0, 10), NumberRange.Empty))
        ];

    [TestCaseSource(nameof(SplitAfterCases))]
    public void SplitAfter((long, (NumberRange, NumberRange)) testCase)
    {
        var (where, expected) = testCase;
        var actual = NumberRange.FromPair(0, 10).SplitAfter(where);

        Assert.That(actual, Is.EqualTo(expected));
    }
}
