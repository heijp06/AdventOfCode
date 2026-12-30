using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class IncrementInstruction(Computer computer, IArgument argument) :
    SingleArgumentInstruction(computer, argument)
{
    public override string Name => "inc";
    protected override void DoExecute() => Argument.SetValue(Argument.GetValue() + 1);
    public override IInstruction Toggle() => new DecrementInstruction(Computer, Argument);
}
