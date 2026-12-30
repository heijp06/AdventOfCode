using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class SubInstruction(Computer computer, IArgument argument1, IArgument argument2) : IInstruction
{
    public void Execute() => argument1.SetValue(argument1.GetValue() - argument2.GetValue());
    public IInstruction Toggle() => new JumpNotZeroInstruction(computer, argument1, argument2);
    public override string ToString() => $"sub {argument1} {argument2}";
}
