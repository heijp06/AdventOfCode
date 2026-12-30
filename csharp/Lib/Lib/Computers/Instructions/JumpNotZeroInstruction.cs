using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal class JumpNotZeroInstruction(Computer computer, IArgument argument1, IArgument argument2) :
    DoubleArgumentInstruction(computer, argument1, argument2)
{
    public override string Name => "jnz";
    protected override void DoExecute()
    {
        if (Argument1.GetValue() != 0)
            Computer.PC += Argument2.GetValue() - 1;
    }
    public override IInstruction Toggle() => new CopyInstruction(Computer, Argument1, Argument2);
}
