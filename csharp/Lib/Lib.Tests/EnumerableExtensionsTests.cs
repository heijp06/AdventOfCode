using Lib.Extensions;

namespace Lib.Tests;

internal class EnumerableExtensionsTests
{
    private static readonly IEnumerable<(int, IEnumerable<string>)> CombinationTestCases = [
        (0, [string.Empty]),
        (1, ["a", "b", "c", "d", "e"]),
        (2, ["ab", "ac", "ad", "ae", "bc", "bd", "be", "cd", "ce", "de"]),
        (3, ["abc", "abd", "abe", "acd", "ace", "ade", "bcd", "bce", "bde", "cde"]),
        (4, ["abcd", "abce", "abde", "acde", "bcde"]),
        (5, ["abcde"])
    ];

    [TestCaseSource(nameof(CombinationTestCases))]
    public void Combinations((int N, IEnumerable<string> Expected) testCase)
    {
        var (n, expected) = testCase;
        Assert.That("abcde".Combinations(n).Select(a => new string([.. a])), Is.EqualTo(expected));
    }
}
