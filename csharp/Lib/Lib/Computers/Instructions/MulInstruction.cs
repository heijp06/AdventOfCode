using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class MulInstruction(Computer computer, IArgument argument1, IArgument argument2) :
    DoubleArgumentInstruction(computer, argument1, argument2)
{
    public override string Name => "mul";
    protected override void DoExecute() => Argument1.SetValue(Argument1.GetValue() * Argument2.GetValue());
}
