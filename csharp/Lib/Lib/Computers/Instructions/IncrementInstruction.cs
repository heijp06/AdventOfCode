using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class IncrementInstruction(IArgument argument) : IInstruction
{
    public void Execute() => argument.SetValue(argument.GetValue() + 1);
    public IInstruction Toggle() => new DecrementInstruction(argument);
    public override string ToString() => $"inc {argument}";
}
