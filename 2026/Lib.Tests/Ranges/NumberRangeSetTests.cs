using Lib.Ranges;
using System.Collections.Immutable;

namespace Lib.Tests.Ranges;

[TestFixture]
internal class NumberRangeSetTests
{
    private static readonly ImmutableList<(NumberRange, ImmutableList<NumberRange>)> AddNumberRangeCases =
        [
            ((0, 8), [(0, 8), (10, 20)]),
            ((0, 9), [(0, 20)]),
            ((0, 10), [(0, 20)]),
            ((10, 15), [(10, 20)]),
            ((13, 17), [(10, 20)]),
            ((15, 20), [(10, 20)]),
            ((20, 30), [(10, 30)]),
            ((21, 30), [(10, 30)]),
            ((22, 30), [(10, 20), (22, 30)]),
        ];

    [TestCaseSource(nameof(AddNumberRangeCases))]
    public void AddNumberRange((NumberRange, ImmutableList<NumberRange>) testCase)
    {
        var (toAdd, expected) = testCase;

        var actual = NumberRangeSet
            .Empty
            .Add((10, 20))
            .Add(toAdd);

        Assert.That(actual, Is.EqualTo(expected));
    }

    private static readonly ImmutableList<(NumberRange, ImmutableList<NumberRange>)> AddNumberRangeMoreComplexCases =
        [
            ((3, 7), [(3, 7), (10, 20), (30, 40), (50, 60)]),
            ((23, 27), [(10, 20), (23, 27), (30, 40), (50, 60)]),
            ((43, 47), [(10, 20), (30, 40), (43, 47), (50, 60)]),
            ((63, 67), [(10, 20), (30, 40), (50, 60), (63, 67)]),
            ((15, 25), [(10, 25), (30, 40), (50, 60)]),
            ((15, 35), [(10, 40), (50, 60)]),
            ((15, 55), [(10, 60)]),
            ((35, 45), [(10, 20), (30, 45), (50, 60)]),
            ((35, 55), [(10, 20), (30, 60)]),
            ((15, 30), [(10, 40), (50, 60)]),
            ((40, 55), [(10, 20), (30, 60)]),
        ];

    [TestCaseSource(nameof(AddNumberRangeMoreComplexCases))]
    public void AddNumberRangeMoreComplex((NumberRange, ImmutableList<NumberRange>) testCase)
    {
        var (toAdd, expected) = testCase;

        //      (30, 40)
        //     /        \
        // (10, 20)    (50, 60)
        var actual = NumberRangeSet
            .Empty
            .Add((30, 40))
            .Add((10, 20))
            .Add((50, 60))
            .Add(toAdd);

        Assert.That(actual, Is.EqualTo(expected));
    }

    [Test]
    public void RemoveSmallerOrEqual()
    {
        //                 (70, 80)
        //               /         \
        //      (30, 40)             (110, 120)
        //     /        \           /          \
        // (10, 20)    (50, 60) (90, 100)    (130, 140)
        var rangeSet = NumberRangeSet
            .Empty
            .Add((70, 80))
            .Add((30, 40))
            .Add((10, 20))
            .Add((50, 60))
            .Add((110, 120))
            .Add((90, 100))
            .Add((130, 140));

        ImmutableList<NumberRange> expected = [(75, 80), (90, 100), (110, 120), (130, 140)];
        var actual = rangeSet.RemoveSmallerOrEqual(74);

        Assert.That(actual, Is.EqualTo(expected));
    }

    [Test]
    public void RemoveGreaterOrEqual()
    {
        //                 (70, 80)
        //               /         \
        //      (30, 40)             (110, 120)
        //     /        \           /          \
        // (10, 20)    (50, 60) (90, 100)    (130, 140)
        var rangeSet = NumberRangeSet
            .Empty
            .Add((70, 80))
            .Add((30, 40))
            .Add((10, 20))
            .Add((50, 60))
            .Add((110, 120))
            .Add((90, 100))
            .Add((130, 140));

        ImmutableList<NumberRange> expected = [(10, 20), (30, 40), (50, 60), (70, 75)];
        NumberRangeSet actual = rangeSet.RemoveGreaterOrEqual(76);

        Assert.That(actual, Is.EqualTo(expected));
    }
}
