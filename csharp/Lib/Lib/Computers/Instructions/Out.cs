using Lib.Computers.Arguments;
using Lib.TextWriters;

namespace Lib.Computers.Instructions;

internal class Out(IArgument argument) : IInstruction
{
    public void Execute()
    {
        using var writer = new ConsoleAndDebugWriter();
        writer.Write(argument.GetValue());
    }
    public IInstruction Toggle() => new Increment(argument);
    public override string ToString() => $"out {argument}";
}
