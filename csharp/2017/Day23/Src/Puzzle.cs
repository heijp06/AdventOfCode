using Lib.Computers;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        var computer = new Computer();
        computer.Load(rows);
        computer.Run();
        return computer.Statistics.GetCallCount("mul");
    }

    public int Part2()
    {
        return -1;
    }
}
