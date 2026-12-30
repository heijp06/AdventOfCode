using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

// Day 23 2016.
internal class ToggleInstruction(Computer computer, IArgument argument) :
    SingleArgumentInstruction(computer, argument)
{
    public override string Name => "tgl";
    protected override void DoExecute()
    {
        var index = Computer.PC + Argument.GetValue() - 1;
        var instructions = Computer.Instructions;
        if (index >= 0 && index < instructions.Count)
            Computer.Instructions[index] = instructions[index].Toggle();
    }
}