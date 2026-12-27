using Src.Arguments;

namespace Src.Instructions;

internal class Decrement(IArgument argument) : IInstruction
{
    public void Execute() => argument.SetValue(argument.GetValue() - 1);
}
