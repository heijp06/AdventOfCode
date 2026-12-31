using Lib.Collections;

namespace Lib.Tests.Collections;

[TestFixture]
internal class SortedValueListTests
{
    [Test]
    public void EmptyListHasCountZero()
    {
        var list = SortedValueList<int>.Empty;

        Assert.That(list.Count, Is.EqualTo(0));
    }

    [Test]
    public void TwoEmptyListsAreTheSameReference()
    {
        var list1 = SortedValueList<int>.Empty;
        var list2 = SortedValueList<int>.Empty;

        Assert.That(list1, Is.SameAs(list2));
    }
}
