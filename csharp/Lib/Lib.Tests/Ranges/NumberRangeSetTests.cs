using Lib.Ranges;
using System.Collections.Immutable;

using RangeList = System.Collections.Immutable.ImmutableList<Lib.Ranges.NumberRange>;

namespace Lib.Tests.Ranges;

[TestFixture]
internal class NumberRangeSetTests
{
    private NumberRangeSet _rangeSet;

    [SetUp]
    public void SetUp()
    {
        //                 (70, 80)
        //               /         \
        //      (30, 40)             (110, 120)
        //     /        \           /          \
        // (10, 20)    (50, 60) (90, 100)    (130, 140)
        _rangeSet = NumberRangeSet
            .Empty
            .Add((70, 80))
            .Add((30, 40))
            .Add((10, 20))
            .Add((50, 60))
            .Add((110, 120))
            .Add((90, 100))
            .Add((130, 140));
    }

    private static readonly ImmutableList<(NumberRange, RangeList)> AddNumberRangeCases =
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
    public void AddNumberRange((NumberRange, RangeList) testCase)
    {
        var (toAdd, expected) = testCase;

        var actual = NumberRangeSet
            .Empty
            .Add((10, 20))
            .Add(toAdd);

        Assert.That(actual, Is.EqualTo(expected));
    }

    private static readonly ImmutableList<(NumberRange, RangeList)> AddNumberRangeMoreComplexCases =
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
            ((21, 29), [(10, 40), (50, 60)]),
            ((41, 49), [(10, 20), (30, 60)])
        ];

    [TestCaseSource(nameof(AddNumberRangeMoreComplexCases))]
    public void AddNumberRangeMoreComplex((NumberRange, RangeList) testCase)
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
        RangeList expected = [(75, 80), (90, 100), (110, 120), (130, 140)];
        var actual = _rangeSet.RemoveSmallerOrEqual(74);

        Assert.That(actual, Is.EqualTo(expected));
    }

    [Test]
    public void RemoveGreaterOrEqual()
    {
        RangeList expected = [(10, 20), (30, 40), (50, 60), (70, 75)];
        NumberRangeSet actual = _rangeSet.RemoveGreaterOrEqual(76);

        Assert.That(actual, Is.EqualTo(expected));
    }

    private static readonly ImmutableList<(long, RangeList, RangeList)>
        SplitBeforeCases =
            [
                (30, [(10, 20)], [(30, 40), (50, 60), (70, 80), (90, 100), (110, 120), (130, 140)]),
                (36, [(10, 20), (30, 35)], [(36, 40), (50, 60), (70, 80), (90, 100), (110, 120), (130, 140)]),
                (41, [(10, 20), (30, 40)], [(50, 60), (70, 80), (90, 100), (110, 120), (130, 140)]),
                (70, [(10, 20), (30, 40), (50, 60)], [(70, 80), (90, 100), (110, 120), (130, 140)]),
                (76, [(10, 20), (30, 40), (50, 60), (70, 75)], [(76, 80), (90, 100), (110, 120), (130, 140)]),
                (81, [(10, 20), (30, 40), (50, 60), (70, 80)], [(90, 100), (110, 120), (130, 140)]),
                (110, [(10, 20), (30, 40), (50, 60), (70, 80), (90, 100)], [(110, 120), (130, 140)]),
                (116, [(10, 20), (30, 40), (50, 60), (70, 80), (90, 100), (110, 115)], [(116, 120), (130, 140)]),
                (121, [(10, 20), (30, 40), (50, 60), (70, 80), (90, 100), (110, 120)], [(130, 140)]),
            ];

    [TestCaseSource(nameof(SplitBeforeCases))]
    public void SplitBefore((long, RangeList, RangeList) testCase)
    {
        var (where, expectedLeft, expectedRight) = testCase;
        var (left, right) = _rangeSet.SplitBefore(where);

        using (Assert.EnterMultipleScope())
        {
            Assert.That(left, Is.EqualTo(expectedLeft));
            Assert.That(right, Is.EqualTo(expectedRight));
        }
    }

    private static readonly ImmutableList<(long, RangeList, RangeList)>
        SplitAfterCases =
            [
                (69, [(10, 20), (30, 40), (50, 60)], [(70, 80), (90, 100), (110, 120), (130, 140)]),
                (35, [(10, 20), (30, 35)], [(36, 40), (50, 60), (70, 80), (90, 100), (110, 120), (130, 140)]),
                (40, [(10, 20), (30, 40)], [(50, 60), (70, 80), (90, 100), (110, 120), (130, 140)]),
                (69, [(10, 20), (30, 40), (50, 60)], [(70, 80), (90, 100), (110, 120), (130, 140)]),
                (75, [(10, 20), (30, 40), (50, 60), (70, 75)], [(76, 80), (90, 100), (110, 120), (130, 140)]),
                (80, [(10, 20), (30, 40), (50, 60), (70, 80)], [(90, 100), (110, 120), (130, 140)]),
                (109, [(10, 20), (30, 40), (50, 60), (70, 80), (90, 100)], [(110, 120), (130, 140)]),
                (115, [(10, 20), (30, 40), (50, 60), (70, 80), (90, 100), (110, 115)], [(116, 120), (130, 140)]),
                (120, [(10, 20), (30, 40), (50, 60), (70, 80), (90, 100), (110, 120)], [(130, 140)]),
            ];

    [TestCaseSource(nameof(SplitAfterCases))]
    public void SplitAfter((long, RangeList, RangeList) testCase)
    {
        var (where, expectedLeft, expectedRight) = testCase;
        var (left, right) = _rangeSet.SplitAfter(where);

        using (Assert.EnterMultipleScope())
        {
            Assert.That(left, Is.EqualTo(expectedLeft));
            Assert.That(right, Is.EqualTo(expectedRight));
        }
    }

    [Test]
    public void Offset()
    {
        RangeList expected =
            [(13, 23), (33, 43), (53, 63), (73, 83), (93, 103), (113, 123), (133, 143)];
        Assert.That(_rangeSet.ApplyOffset(3), Is.EqualTo(expected));
    }

    [Test]
    public void Negate()
    {
        RangeList expected =
            [(-140, -130), (-120, -110), (-100, -90), (-80, -70), (-60, -50), (-40, -30), (-20, -10)];
        Assert.That(_rangeSet.Negate(), Is.EqualTo(expected));
    }

    [Test]
    public void First()
    {
        Assert.That(_rangeSet.First(), Is.EqualTo(NumberRange.FromPair(10, 20)));
    }

    [Test]
    public void Last()
    {
        Assert.That(_rangeSet.Last(), Is.EqualTo(NumberRange.FromPair(130, 140)));
    }

    private static readonly ImmutableList<(RangeList, RangeList, RangeList)> AppendTestCases =
        [
            (
                [(4, 5), (1, 2), (7, 8)],
                [(13, 14), (10, 11), (16, 17)],
                [(1, 2), (4, 5), (7, 8), (10, 11), (13, 14), (16, 17)]
            ),
            (
                [(4, 5), (1, 2), (7, 8)],
                [(12, 13), (9, 10), (15, 16)],
                [(1, 2), (4, 5), (7, 10), (12, 13), (15, 16)]
            ),
            (
                [(4, 5), (1, 2), (7, 8)],
                [(11, 12), (8, 9), (14, 15)],
                [(1, 2), (4, 5), (7, 9), (11, 12), (14, 15)]
            ),
            (
                [(4, 5), (1, 2), (7, 8)],
                [(10, 11), (7, 8), (13, 14)],
                [(1, 2), (4, 5), (7, 8), (10, 11), (13, 14)]
            ),
        ];

    [TestCaseSource(nameof(AppendTestCases))]
    public void Append((RangeList Left, RangeList Right, RangeList Expected) testCase)
    {
        var left = testCase.Left.Aggregate(NumberRangeSet.Empty, (acc, range) => acc.Add(range));
        var right = testCase.Right.Aggregate(NumberRangeSet.Empty, (acc, range) => acc.Add(range));

        var actual = left.Append(right);

        Assert.That(actual, Is.EqualTo(testCase.Expected));
    }

    private static readonly RangeList RemoveCases =
        [(10, 20), (30, 40), (50, 60), (70, 80), (90, 100), (110, 120), (130, 140)];

    [TestCaseSource(nameof(RemoveCases))]
    public void Remove(NumberRange remove)
    {
        var expected = _rangeSet.Where(range => range != remove);
        var actual = _rangeSet.Remove(remove);

        Assert.That(actual, Is.EqualTo(expected));
    }

    public static readonly ImmutableList<(NumberRange, RangeList)> RemoveComplexCases =
        [
            ((23, 27), [(10, 20), (30, 40), (50, 60), (70, 80), (90, 100), (110, 120), (130, 140)]),
            ((10, 15), [(16, 20), (30, 40), (50, 60), (70, 80), (90, 100), (110, 120), (130, 140)]),
            ((13, 17), [(10, 12), (18, 20), (30, 40), (50, 60), (70, 80), (90, 100), (110, 120), (130, 140)]),
            ((15, 20), [(10, 14), (30, 40), (50, 60), (70, 80), (90, 100), (110, 120), (130, 140)]),
            ((70, 75), [(10, 20), (30, 40), (50, 60), (76, 80), (90, 100), (110, 120), (130, 140)]),
            ((73, 77), [(10, 20), (30, 40), (50, 60), (70, 72), (78, 80), (90, 100), (110, 120), (130, 140)]),
            ((75, 80), [(10, 20), (30, 40), (50, 60), (70, 74), (90, 100), (110, 120), (130, 140)]),
            ((10, 135), [(136, 140)]),
            ((15, 135), [(10, 14), (136, 140)]),
            ((15, 140), [(10, 14)]),
            ((10, 140), [])
        ];

    [TestCaseSource(nameof(RemoveComplexCases))]
    public void RemoveComplex((NumberRange, RangeList) testCase)
    {
        var (remove, expected) = testCase;
        var actual = _rangeSet.Remove(remove);

        Assert.That(actual, Is.EqualTo(expected));
    }
}
