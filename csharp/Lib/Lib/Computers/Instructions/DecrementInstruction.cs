using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class DecrementInstruction(IArgument argument) : IInstruction
{
    public void Execute() => argument.SetValue(argument.GetValue() - 1);
    public IInstruction Toggle() => new IncrementInstruction(argument);
    public override string ToString() => $"dec {argument}";
}
