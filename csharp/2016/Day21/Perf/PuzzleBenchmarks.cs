using BenchmarkDotNet.Attributes;
using Lib;
using Src;

namespace Perf;

public class PuzzleBenchmarks
{
    private readonly Puzzle _puzzle = new Puzzle(Input.Rows("Perf"));

    [Benchmark]
    public void DoPart1()
    {
        _puzzle.Part1();
    }

    //[Benchmark]
    //public void DoPart2()
    //{
    //    _puzzle.Part2();
    //}
}
