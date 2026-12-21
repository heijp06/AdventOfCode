using BenchmarkDotNet.Running;

namespace Lib.Benchmark;

internal class Program
{
    static void Main(string[] args)
    {
        var summary = BenchmarkRunner.Run<NumberRangeSetBenchMarks>();
    }
}
