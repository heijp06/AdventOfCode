using System.Collections.Immutable;

namespace Debugger.Commands;

internal class HelpCommand(Debugger debugger) : Command(debugger)
{
    public override IReadOnlyList<string> Names => ["help", "h", "?"];
    public override string Description => "Show help";
    public override void Execute(ImmutableArray<string> tokens)
    {
        if (tokens.Length == 1)
        {
            ShowGenericHelp();
            return;
        }

        ShowCommandSpecificHelp(tokens[1..]);
    }

    private void ShowCommandSpecificHelp(ImmutableArray<string> tokens)
    {
        var command = Debugger.FindCommand(tokens);
        if (command == null)
            Debugger.Error($"Unknown command {tokens[0]}");
        else
            command.Help(tokens);
    }

    private void ShowGenericHelp()
    {
        foreach (var command in Debugger.Commands)
            GetBasicHelp(command);
    }

    private void GetBasicHelp(ICommand command)
    {
        var names = string.Join(", ", command.Names) + ":";
        Debugger.Information($"{names,-30} {command.Description}");
    }
}
