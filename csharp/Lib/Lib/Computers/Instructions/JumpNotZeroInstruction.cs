using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class JumpNotZeroInstruction(Computer computer, IArgument argument1, IArgument argument2) : IInstruction
{
    public void Execute()
    {
        if (argument1.GetValue() != 0)
            computer.PC += argument2.GetValue() - 1;
    }
    public IInstruction Toggle() => new CopyInstruction(computer, argument1, argument2);
    public override string ToString() => $"jnz {argument1} {argument2}";
}
