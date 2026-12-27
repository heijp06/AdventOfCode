using BenchmarkDotNet.Attributes;
using Lib.Ranges;

namespace Lib.Benchmark;

public class NumberRangeSetBenchMarks
{
    private const int N = 1024;

    [Benchmark]
    public NumberRangeSet Offset()
    {
        var toAdd = NumberRangeSet.Empty.Add(0);
        var rangeSet = NumberRangeSet.Empty;

        for (int i = 0; i < N; i++)
        {
            rangeSet = rangeSet.Append(toAdd.ApplyOffset(i));
        }

        return rangeSet;
    }
}
