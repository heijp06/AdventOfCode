using System.Collections.Immutable;

namespace Debugger.Commands;

internal class LoadCommand(Debugger debugger) : Command(debugger)
{
    public override IReadOnlyList<string> Names => ["load", "l"];
    public override string Description => "Load a program";
    public override void Execute(ImmutableArray<string> tokens)
    {
        if (tokens.Length < 2)
        {
            Error("Supply a file name");
            return;
        }

        var filename = tokens[1];
        if (!File.Exists(filename))
        {
            Error($"File '{filename}' does not exist");
            return;
        }

        Debugger.Load(filename);
    }
    public override void Help(ImmutableArray<string> tokens)
    {
        Information($"{tokens[0]} <filename>");
        Information($"Load a file into the debugger.");
    }
}
