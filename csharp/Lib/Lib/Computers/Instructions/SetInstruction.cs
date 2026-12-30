using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class SetInstruction(Computer computer, IArgument argument1, IArgument argument2) : IInstruction
{
    public void Execute() => argument1.SetValue(argument2.GetValue());
    public IInstruction Toggle() => new JumpNotZeroInstruction(computer, argument1, argument2);
    public override string ToString() => $"set {argument1} {argument2}";
}
