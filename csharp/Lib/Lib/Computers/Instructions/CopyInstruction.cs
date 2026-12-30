using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class CopyInstruction(Computer computer, IArgument argument1, IArgument argument2) : IInstruction
{
    public void Execute() => argument2.SetValue(argument1.GetValue());
    public IInstruction Toggle() => new JumpNotZeroInstruction(computer, argument1, argument2);
    public override string ToString() => $"cpy {argument1} {argument2}";
}
