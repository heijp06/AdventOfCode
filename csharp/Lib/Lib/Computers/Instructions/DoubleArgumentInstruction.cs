using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal abstract class DoubleArgumentInstruction(Computer computer, IArgument argument1, IArgument argument2)
    : Instruction(computer)
{
    protected IArgument Argument1 { get; } = argument1;
    protected IArgument Argument2 { get; } = argument2;
    public override IInstruction Toggle() => new JumpNotZeroInstruction(Computer, Argument1, Argument2);
    public override string ToString() => $"{Name} {Argument1} {Argument2}";
}
