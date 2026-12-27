using Lib.Extensions;
using Src.Arguments;
using Src.Instructions;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1(int a = 7)
    {
        var computer = new Computer();
        var instructions = Parse(computer, a);

        while (computer.PC < instructions.Count)
            instructions[computer.PC++].Execute();

        return computer.A;
    }

    public int Part2()
    {
        return -1;
    }

    private ImmutableList<IInstruction> Parse(Computer computer, int a)
    {
        ImmutableList<string> code = [$"cpy {a} a", .. rows];
        return [.. code.Select(line => Parse(computer, line))];
    }

    private static IInstruction Parse(Computer computer, string line)
    {
        return line[0] switch
        {
            'c' => new Copy(GetArgument(computer, line, 1), GetArgument(computer, line, 2)),
            'i' => new Increment(GetArgument(computer, line, 1)),
            'd' => new Decrement(GetArgument(computer, line, 1)),
            'j' => new JumpNotZero(computer, GetArgument(computer, line, 1), GetArgument(computer, line, 2)),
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
            _ => new Literal(argument.Ints().First()),
        };
    }
}
