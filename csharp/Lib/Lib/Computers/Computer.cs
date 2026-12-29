using Lib.Computers.Arguments;
using Lib.Computers.Instructions;
using Lib.Extensions;
using Lib.TextWriters;

namespace Lib.Computers;

public class Computer()
{
    private readonly Dictionary<char, int> _registers = [];
    public int PC { get; set; }
    public int this[char c]
    {
        get => _registers[c];
        set => _registers[c] = value;
    }
    public override string ToString()
    {
        var registers = string.Join(' ', _registers.OrderBy(kvp => kvp.Key).Select(kvp => $"{kvp.Key}={kvp.Value}"));
        return $"{registers} PC={PC}";
    }

    public List<IInstruction> Instructions { get; } = [];
    public bool Halted => PC >= Instructions.Count;
    public static Computer Parse(IEnumerable<string> code)
    {
        var computer = new Computer();
        computer.Load(code);
        return computer;
    }
    public void Load(IEnumerable<string> code)
    {
        Reset();
        Instructions.AddRange([.. code.Select(line => Parse(this, line))]);
    }

    public void Reset()
    {
        _registers.Clear();
        Instructions.Clear();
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
        return argument[0] == '-' || char.IsDigit(argument[0])
            ? new Literal(argument.Ints(true).First())
            : new Register(computer, argument[0]);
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
