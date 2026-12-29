using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class ToggleInstruction(Computer computer, IArgument argument) : IInstruction
{
    public void Execute()
    {
        var index = computer.PC + argument.GetValue() - 1;
        var instructions = computer.Instructions;
        if (index >= 0 && index < instructions.Count)
            computer.Instructions[index] = instructions[index].Toggle();
    }
    public IInstruction Toggle() => new Increment(argument);
    public override string ToString() => $"tgl {argument}";
}