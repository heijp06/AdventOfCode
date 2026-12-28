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
}
