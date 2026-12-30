using Lib.Computers.Arguments;
using Lib.TextWriters;

namespace Lib.Computers.Instructions;

internal class OutInstruction(Computer computer, IArgument argument) : SingleArgumentInstruction(computer, argument)
{
    public override string Name => "out";
    protected override void DoExecute()
    {
        using var writer = new ConsoleAndDebugWriter();
        writer.Write(Argument.GetValue());
    }
}
