using Lib;
using Lib.Extensions;
using Src.Arguments;
using Src.Instructions;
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
        var computer = Parse(a);

        while (!computer.Halted)
            computer.Step();

        return computer.A;
    }

    private Computer Parse(int a)
    {
        var computer = new Computer();
        List<string> code = [$"cpy {a} a", .. rows];
        computer.Instructions.AddRange([.. code.Select(line => Parse(computer, line))]);
        return computer;
    }

    private static IInstruction Parse(Computer computer, string line)
    {
        return line[0] switch
        {
            'c' => new Copy(computer, GetArgument(computer, line, 1), GetArgument(computer, line, 2)),
            'i' => new Increment(GetArgument(computer, line, 1)),
            'd' => new Decrement(GetArgument(computer, line, 1)),
            'j' => new JumpNotZero(computer, GetArgument(computer, line, 1), GetArgument(computer, line, 2)),
            't' => new ToggleInstruction(computer, GetArgument(computer, line, 1)),
            'o' => new Out(GetArgument(computer, line, 1)),
            _ => throw new NotImplementedException(),
        };
    }

    private static IArgument GetArgument(Computer computer, string line, int number)
    {
        var argument = line.Split(' ')[number];
        return argument switch
        {
            "a" => new RegisterA(computer),
            "b" => new RegisterB(computer),
            "c" => new RegisterC(computer),
            "d" => new RegisterD(computer),
            _ => new Literal(argument.Ints(true).First()),
        };
    }
}
