using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class CopyInstruction(Computer computer, IArgument argument1, IArgument argument2)
    : DoubleArgumentInstruction(computer, argument1, argument2)
{
    public override string Name => "cpy";
    protected override void DoExecute() => Argument2.SetValue(Argument1.GetValue());
}
