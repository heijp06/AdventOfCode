using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class DecrementInstruction(Computer computer, IArgument argument) :
    SingleArgumentInstruction(computer, argument)
{
    public override string Name => "dec";
    protected override void DoExecute() => Argument.SetValue(Argument.GetValue() - 1);
}
