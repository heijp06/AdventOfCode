using System.Collections.Immutable;

namespace Debugger.Commands;

internal class QuitCommand(Debugger debugger) : Command(debugger)
{
    public override IReadOnlyList<string> Names => ["quit", "q", "exit"];
    public override string Description => "Quit the debugger";
    public override void Execute(ImmutableArray<string> tokens)
    {
        if (tokens.Length > 1)
        {
            Debugger.Error($"{Names[0]} expects no arguments.");
            return;
        }
        Debugger.Stop = true;
    }
}
