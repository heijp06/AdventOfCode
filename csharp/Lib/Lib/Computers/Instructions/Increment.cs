using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class Increment(IArgument argument) : IInstruction
{
    public void Execute() => argument.SetValue(argument.GetValue() + 1);
    public IInstruction Toggle() => new Decrement(argument);
    public override string ToString() => $"inc {argument}";
}
