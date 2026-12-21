using BenchmarkDotNet.Running;
using Perf;

namespace Benchmark;

internal class Program
{

    static void Main(string[] args)
    {
        BenchmarkRunner.Run<PuzzleBenchmarks>();
    }
}
