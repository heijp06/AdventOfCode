using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class Copy(Computer computer, IArgument argument1, IArgument argument2) : IInstruction
{
    public void Execute() => argument2.SetValue(argument1.GetValue());
    public IInstruction Toggle() => new JumpNotZero(computer, argument1, argument2);
    public override string ToString() => $"cpy {argument1} {argument2}";
}
