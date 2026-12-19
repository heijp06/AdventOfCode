namespace Lib.Tests;

[TestFixture]
internal class GridExtensionsTests
{
    [Test]
    public void GetDistances()
    {
        var grid = new Grid([
                "#.#####",
                "#.....#",
                "#.###.#",
                "#.#...#",
                "#.#####",
                "#.....#",
                "#####.#",
            ]);

        int[,] expected =
        {
            { -1, 10, -1, -1, -1, -1, -1 },
            { -1, 9, 10, 11, 12, 13, -1 },
            { -1, 8, -1, -1, -1, 14, -1 },
            { -1, 7, -1, 17, 16, 15, -1 },
            { -1, 6, -1, -1, -1, -1, -1 },
            { -1, 5, 4, 3, 2, 1, -1 },
            { -1, -1, -1, -1, -1, 0, -1 },
        };

        var actual = grid.GetDistances((6, 5));

        Assert.That(actual, Is.EqualTo(expected));
    }
}
