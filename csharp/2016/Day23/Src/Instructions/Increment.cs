using Src.Arguments;

namespace Src.Instructions;

internal class Increment(IArgument argument) : IInstruction
{
    public void Execute() => argument.SetValue(argument.GetValue() + 1);
    public override string ToString() => $"inc {argument}";
}
