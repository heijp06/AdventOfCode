using Src.Arguments;

namespace Src.Instructions;

internal class Copy(IArgument argument1, IArgument argument2) : IInstruction
{
    public void Execute() => argument2.SetValue(argument1.GetValue());
    public override string ToString() => $"cpy {argument1} {argument2}";
}
