using Lib.Computers.Arguments;

namespace Lib.Computers.Instructions;

internal abstract class SingleArgumentInstruction(Computer computer, IArgument argument)
    : Instruction(computer)
{
    protected IArgument Argument { get; } = argument;
    public override IInstruction Toggle() => new IncrementInstruction(Computer, Argument);
    public override string ToString() => $"{Name} {Argument}";
}
