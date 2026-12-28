using Lib.Extensions;

namespace Lib.Tests;

internal class EnumerableExtensionsTests
{
    [Test]
    public void Combinations2()
    {
        IEnumerable<string> expected = ["ab", "ac", "ad", "ae", "bc", "bd", "be", "cd", "ce", "de"];

        Assert.That("abcde".Combinations(2).Select(a => new string([.. a])), Is.EqualTo(expected));
    }

    [Test]
    public void Combinations3()
    {
        IEnumerable<string> expected = ["abc", "abd", "abe", "acd", "ace", "ade", "bcd", "bce", "bde", "cde"];

        Assert.That("abcde".Combinations(3).Select(a => new string([.. a])), Is.EqualTo(expected));
    }
}
