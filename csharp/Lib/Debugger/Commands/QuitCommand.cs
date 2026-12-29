using System.Collections.Immutable;

namespace Debugger.Commands;

internal class QuitCommand(Debugger debugger) : ICommand
{
    public IReadOnlyList<string> Names => ["quit", "q", "exit"];
    public string Description => "Quit the debugger";
    public void Execute(ImmutableArray<string> tokens)
    {
        if (tokens.Length > 1)
        {
            debugger.Error($"{Names[0]} expects no arguments.");
            return;
        }
        debugger.Stop = true;
    }
}
