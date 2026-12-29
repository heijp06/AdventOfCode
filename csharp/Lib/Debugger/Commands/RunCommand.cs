using System.Collections.Immutable;

namespace Debugger.Commands;

internal class RunCommand(Debugger debugger) : Command(debugger)
{
    public override IReadOnlyList<string> Names => ["run", "r"];
    public override string Description => "Run until end or the next breakpoint";
    public override void Execute(ImmutableArray<string> tokens)
    {
        if (Computer.Instructions.Count == 0)
        {
            Error("No program loaded, cannot run");
            return;
        }

        if (Computer.Halted)
        {
            Debugger.Reload();
            return;
        }

        do
        {
            Computer.Step();
        } while (!Computer.Halted && !Breakpoints.Contains(Computer.PC));

        Debugger.DrawState();
    }
}
