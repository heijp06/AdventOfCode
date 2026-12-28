using Lib.Extensions;

namespace Lib.Tests.Extensions;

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

    private static readonly IEnumerable<(int, IEnumerable<string>)> PermutationTestCases = [
        (0, [string.Empty]),
        (1, ["a"]),
        (2, ["ab", "ba"]),
        (3, ["abc", "acb", "bac", "bca", "cab", "cba"]),
        (4, ["abcd", "abdc", "acbd", "acdb", "adbc", "adcb", "bacd", "badc", "bcad", "bcda", "bdac", "bdca",
             "cabd", "cadb", "cbad", "cbda", "cdab", "cdba", "dabc", "dacb", "dbac", "dbca", "dcab", "dcba"])
    ];

    [TestCaseSource(nameof(PermutationTestCases))]
    public void Permutation((int N, IEnumerable<string> Expected) testCase)
    {
        var (n, expected) = testCase;
        Assert.That("abcde".Take(n).Permutations().Select(a => new string([.. a])), Is.EqualTo(expected));
    }
}
