using Lib.Computers;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableArray<string> rows)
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
        var computer = new Computer();
        computer.Load(rows);
        computer['a'] = 1;
        for (int i = 0; i < 8; i++)
            computer.Step();
        var b = computer['b'];
        var c = computer['c'];
        computer['b'] = 0;
        computer.PC = computer.Instructions.Count - 2;
        computer.Step();
        var step = computer['b'];

        var sqrt = (int)Math.Sqrt(c);
        var sieve = new bool[c + 1];
        var p = 2;
        while (p <= sqrt)
        {
            for (var i = 2 * p; i <= c; i += p)
                sieve[i] = true;
            while (sieve[++p]) ;
        }

        var h = 0;
        for (var i = b; i <= c; i += step)
            h += sieve[i] ? 1 : 0;

        return h;
    }
}
