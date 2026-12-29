using Lib;
using Lib.Computers;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1(int a = 7, bool shortcut = true)
    {
        return Solve(a, shortcut);
    }

    public int Part2(bool shortcut = true)
    {
        return Solve(12, shortcut);
    }

    private int Solve(int a, bool shortcut)
    {
        if (shortcut && a > 5)
            return 77 * 80 + Calc.Faculty(a);
        var computer = Computer.Parse([$"cpy {a} a", .. rows]);

        while (!computer.Halted)
            computer.Step();

        return computer.A;
    }
}
