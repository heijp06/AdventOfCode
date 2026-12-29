using Lib.TextWriters;
using Src.Instructions;

namespace Src;

internal class Computer()
{
    public int A { get; set; }
    public int B { get; set; }
    public int C { get; set; }
    public int D { get; set; }
    public int PC { get; set; }
    public override string ToString() => $"A={A} B={B} C={C} D={D} PC={PC}";
    public List<IInstruction> Instructions { get; } = [];
    public bool Halted => PC >= Instructions.Count;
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
}
