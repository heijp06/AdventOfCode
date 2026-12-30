using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class SetInstruction(Computer computer, IArgument argument1, IArgument argument2) :
    DoubleArgumentInstruction(computer, argument1, argument2)
{
    public override string Name => "set";
    protected override void DoExecute() => Argument1.SetValue(Argument2.GetValue());
}
