using Src;
using System.Collections.Immutable;

namespace Test;

public class PuzzleTests
{
    [Test]
    public void Test1()
    {
        Assert.Pass();
    }

    [TestCaseSource(nameof(TestData2))]
    public void Test2((ImmutableList<string>, int) tuple)
    {
        var (rows, expected) = tuple;
        var puzzle = new Puzzle(rows);
        Assert.That(puzzle.Part2(), Is.EqualTo(expected));
    }

    private static readonly ImmutableList<(ImmutableList<string>, int)> TestData2 = [
        ([
            "#...#",
            ".....",
            ".....",
            ".....",
            "#...#", ], 1 ),
        ([
            ".#...",
            "....#",
            ".....",
            "#....",
            "...#.", ], 1),
        ([
            "..#..",
            ".....",
            "#...#",
            ".....",
            "..#..", ], 1),
        ([
            "....#..",
            ".......",
            "#......",
            ".......",
            "......#",
            ".......",
            "..#....", ], 1),
        ([
            "#..#..#",
            ".......",
            ".......",
            "#..#..#",
            ".......",
            ".......",
            "#..#..#", ], 6),
        ([
            "..#....",
            "....#..",
            ".#....#",
            "...#...",
            "#....#.",
            "..#....",
            "....#..", ], 6),
        ([
            "#.###",
            ".##.#",
            "##.##",
            ".#.#.",
            ".##.#", ], 5),
        ([
            "#######",
            "#######",
            "#######",
            "#######",
            "#######",
            "#######",
            "#######", ], 196),
        ];
}
