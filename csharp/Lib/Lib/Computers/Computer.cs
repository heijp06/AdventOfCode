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
    public Statistics Statistics { get; } = new();
    public static Computer Parse(IEnumerable<string> code)
    {
        var computer = new Computer();
        computer.Load(code);
        return computer;
    }
    public void Load(IEnumerable<string> code)
    {
        Clear();
        Instructions.AddRange([.. code.Select(Parse)]);
    }

    public void Clear()
    {
        PC = 0;
        _registers.Clear();
        Statistics.Clear();
        Instructions.Clear();
    }

    private IInstruction Parse(string line)
    {
        var tokens = line.Split(' ');
        Statistics.AddInstruction(tokens[0]);
        return tokens[0] switch
        {
            "add" => new AddInstruction(this, GetArgument(tokens[1]), GetArgument(tokens[2])),
            "cpy" => new CopyInstruction(this, GetArgument(tokens[1]), GetArgument(tokens[2])),
            "dec" => new DecrementInstruction(this, GetArgument(tokens[1])),
            "inc" => new IncrementInstruction(this, GetArgument(tokens[1])),
            "jnz" => new JumpNotZeroInstruction(this, GetArgument(tokens[1]), GetArgument(tokens[2])),
            "mul" => new MulInstruction(this, GetArgument(tokens[1]), GetArgument(tokens[2])),
            "out" => new OutInstruction(this, GetArgument(tokens[1])),
            "tgl" => new ToggleInstruction(this, GetArgument(tokens[1])),
            "set" => new SetInstruction(this, GetArgument(tokens[1]), GetArgument(tokens[2])),
            "sub" => new SubInstruction(this, GetArgument(tokens[1]), GetArgument(tokens[2])),
            _ => throw new NotImplementedException(),
        };
    }
    private IArgument GetArgument(string argument)
    {
        return argument[0] == '-' || char.IsDigit(argument[0])
            ? new Literal(argument.Ints(true).First())
            : new Register(this, argument[0]);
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
    public void InsertInstruction(int index, string text)
    {
        if (index < 0 || index > Instructions.Count)
            return;
        var instruction = Parse(text);
        Instructions.Insert(index, instruction);
        if (index <= PC)
            PC++;
    }
}
