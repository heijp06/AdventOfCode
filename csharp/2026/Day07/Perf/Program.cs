using BenchmarkDotNet.Running;

namespace Perf;

internal class Program
{

    static void Main(string[] args)
    {
        BenchmarkRunner.Run<PuzzleBenchmarks>();
    }
}
