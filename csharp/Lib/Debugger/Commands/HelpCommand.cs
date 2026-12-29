using System.Collections.Immutable;

namespace Debugger.Commands;

internal class HelpCommand(Debugger debugger) : ICommand
{
    public IReadOnlyList<string> Names => ["help", "h", "?"];
    public string Description => "Show help";
    public void Execute(ImmutableArray<string> tokens)
    {
        foreach (var command in debugger.Commands)
        {
            var names = string.Join(", ", command.Names) + ":";
            debugger.Information($"{names,-30} {command.Description}");
        }
    }
}
