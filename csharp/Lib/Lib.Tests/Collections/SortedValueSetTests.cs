using Lib.Collections;
using System.Collections.Immutable;

namespace Lib.Tests.Collections;

[TestFixture]
internal class SortedValueSetTests
{
    [TestCase(0)]
    [TestCase(1)]
    [TestCase(2)]
    [TestCase(3)]
    [TestCase(10)]
    public void CountEqualsNumberOfDistinctItems(int count)
    {
        var set = Enumerable
            .Range(1, count)
            .Aggregate(SortedValueSet<int>.Empty, (acc, i) => acc.Add(i));

        Assert.That(set, Has.Count.EqualTo(count));
    }

    [TestCase(0)]
    [TestCase(1)]
    [TestCase(2)]
    [TestCase(3)]
    [TestCase(10)]
    public void CheckEnumerable(int count)
    {
        IEnumerable<int> sequence = Enumerable
            .Range(1, count);
        var set = sequence
            .Aggregate(SortedValueSet<int>.Empty, (acc, i) => acc.Add(i));

        Assert.That(set, Is.EqualTo(sequence));
    }

    [TestCase(1)]
    [TestCase(2)]
    [TestCase(3)]
    [TestCase(10)]
    public void First(int count)
    {
        IEnumerable<int> sequence = Enumerable
            .Range(1, count)
            .Reverse();
        var set = sequence
            .Aggregate(SortedValueSet<int>.Empty, (acc, i) => acc.Add(i));

        Assert.That(set.First(), Is.EqualTo(1));
    }

    [TestCase(1)]
    [TestCase(2)]
    [TestCase(3)]
    [TestCase(10)]
    public void Last(int count)
    {
        IEnumerable<int> sequence = Enumerable
            .Range(1, count)
            .Reverse();
        var set = sequence
            .Aggregate(SortedValueSet<int>.Empty, (acc, i) => acc.Add(i));

        Assert.That(set.Last(), Is.EqualTo(count));
    }

    private static readonly ImmutableArray<(ImmutableArray<int>, ImmutableArray<int>)> SameReferenceCases = [
        ([], []),
        ([1, 2], [2, 1]),
        ([2], [2, 2]),
        ([1, 2, 3, 4], [1, 3, 2, 4])
    ];

    [TestCaseSource(nameof(SameReferenceCases))]
    public void ReferencesAreEqualWhenItemsAreAddedInDifferentOrder(
        (ImmutableArray<int>, ImmutableArray<int>) testCase)
    {
        var (list1, list2) = testCase;
        var set1 = list1.Aggregate(SortedValueSet<int>.Empty, (acc, i) => acc.Add(i));
        var set2 = list2.Aggregate(SortedValueSet<int>.Empty, (acc, i) => acc.Add(i));

        Assert.That(set1, Is.SameAs(set2));
    }

    [TestCaseSource(nameof(SameReferenceCases))]
    public void ReferencesAreEqualWhenItemsAreRemovedInDifferentOrder(
        (ImmutableArray<int>, ImmutableArray<int>) testCase)
    {
        var set = Enumerable
            .Range(0, 6)
            .Aggregate(SortedValueSet<int>.Empty, (acc, i) => acc.Add(i));

        var (list1, list2) = testCase;
        var set1 = list1.Aggregate(set, (acc, i) => acc.Remove(i));
        var set2 = list2.Aggregate(set, (acc, i) => acc.Remove(i));

        Assert.That(set1, Is.SameAs(set2));
    }
}
