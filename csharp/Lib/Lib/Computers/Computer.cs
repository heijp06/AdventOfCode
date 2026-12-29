using Lib.Computers.Arguments;
using Lib.Computers.Instructions;
using Lib.Extensions;
using Lib.TextWriters;

namespace Lib.Computers;

public class Computer()
{
    public int A { get; set; }
    public int B { get; set; }
    public int C { get; set; }
    public int D { get; set; }
    public int PC { get; set; }
    public override string ToString() => $"A={A} B={B} C={C} D={D} PC={PC}";
    public List<IInstruction> Instructions { get; } = [];
    public bool Halted => PC >= Instructions.Count;
    public static Computer Parse(IEnumerable<string> code)
    {
        var computer = new Computer();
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
    public void Step() => Instructions[PC++].Execute();
    internal void Dump()
    {
        using var writer = new ConsoleAndDebugWriter();
        var me = ToString();
        string line = new('-', me.Length);
        writer.WriteLine(line);
        writer.WriteLine(me);
        writer.WriteLine(line);
        if (Halted)
        {
            writer.WriteLine("HALTED");
        }
        else
        {
            for (int i = 0; i < Instructions.Count; i++)
            {
                writer.Write(i == PC ? "> " : "  ");
                writer.Write($"{i,2} ");
                writer.WriteLine(Instructions[i]);
            }
        }
        writer.WriteLine(line);
    }
    internal void DumpAt(int pc)
    {
        if (PC == pc)
            Dump();
    }
    internal void DumpAfter(int pc)
    {
        if (PC > pc)
            Dump();
    }

    public void Run()
    {
        while (!Halted)
            Step();
    }
}
