using System.Collections.Immutable;

namespace Lib.Tests;

[TestFixture]
internal class GridExtensionsTests
{
    private static readonly ImmutableList<(ImmutableList<string>, int[,])> TestCases =
        [
            (
                [
                    "#.#####",
                    "#.....#",
                    "#.###.#",
                    "#.#...#",
                    "#.#####",
                    "#.....#",
                    "#####.#",
                ]
            ,
                new[,] {
                    { -1, 10, -1, -1, -1, -1, -1 },
                    { -1, 9, 10, 11, 12, 13, -1 },
                    { -1, 8, -1, -1, -1, 14, -1 },
                    { -1, 7, -1, 17, 16, 15, -1 },
                    { -1, 6, -1, -1, -1, -1, -1 },
                    { -1, 5, 4, 3, 2, 1, -1 },
                    { -1, -1, -1, -1, -1, 0, -1 },
                }
            ),
            (
                [
                    "#########",
                    "#@..#@..#",
                    "#.#.#.###",
                    "#.#S#..S#",
                    "#########"
                ]
            ,
                new[,] {
                    { -1, -1, -1, -1, -1, -1, -1, -1, -1 },
                    { -1, 4, 3, 2, -1, 4, 5, 6, -1 },
                    { -1, 5, -1, 1, -1, 3, -1, -1, -1 },
                    { -1, 6, -1, 0, -1, 2, 1, 0, -1 },
                    { -1, -1, -1, -1, -1, -1, -1, -1, -1 }
                }
            ),
            (
                [
                    "#########",
                    "#@..#@..#",
                    "#.#.#.###",
                    "#.#S#..S#",
                    "#########"
                ]
            ,
                new[,] {
                    { -1, -1, -1, -1, -1, -1, -1, -1, -1 },
                    { -1, -1, -1, -1, -1, 4, 5, 6, -1 },
                    { -1, -1, -1, -1, -1, 3, -1, -1, -1 },
                    { -1, -1, -1, -1, -1, 2, 1, 0, -1 },
                    { -1, -1, -1, -1, -1, -1, -1, -1, -1 }
                }
            )
        ];

    [TestCaseSource(nameof(TestCases))]
    public void GetDistances((ImmutableList<string> Grid, int[,] Distances) testCase)
    {
        var grid = new Grid(testCase.Grid);
        ImmutableList<(int, int)> exits = [];
        for (int row = 0; row < grid.Height; row++)
            for (int column = 0; column < grid.Width; column++)
                if (testCase.Distances[row, column] == 0)
                    exits = exits.Add((row, column));
        var actual = grid.GetDistances([.. exits]);

        Assert.That(actual, Is.EqualTo(testCase.Distances));
    }
}
