using System.Collections.Immutable;

namespace Debugger.Commands;

internal class StepCommand(Debugger debugger) : Command(debugger)
{
    public override IReadOnlyList<string> Names => ["step", "s"];
    public override string Description => "Execute next command and break. Hint, press <Enter> to step.";
    public override void Execute(ImmutableArray<string> tokens)
    {
        if (Computer.Instructions.Count == 0)
        {
            Error("No program loaded, cannot step");
            return;
        }

        if (Computer.Halted)
            Debugger.Reload();
        Computer.Step();
        Debugger.DrawState();
    }
}
