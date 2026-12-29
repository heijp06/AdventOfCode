using System.Collections.Immutable;

namespace Debugger.Commands;

internal class BreakpointCommand(Debugger debugger) : Command(debugger)
{
    public override IReadOnlyList<string> Names => ["breakpoint", "break", "b", "bp"];
    public override string Description => "Toggle a breakpoint";
    public override void Execute(ImmutableArray<string> tokens)
    {
        string argument = tokens.Length > 1 ? tokens[1] : string.Empty;
        if (tokens.Length < 2)
            Toggle(Computer.PC);
        else if (int.TryParse(argument, out var line) && line >= 0 && line < Computer.Instructions.Count)
            Toggle(line);
        else if (argument == "cl" || argument == "clear")
            Breakpoints.Clear();
        else
        {
            Error($"Invalid argument '{argument}'");
            return;
        }
        Debugger.DrawState();
    }

    private void Toggle(int line) => _ = Breakpoints.Add(line) || Breakpoints.Remove(line);

    public override void Help(ImmutableArray<string> tokens)
    {
        var command = tokens[0];
        Information($"Usage: {command} [argument]");
        Information($"{command,-23} Toggle a breakpoint at the current line");
        Information($"{command + " <number>",-23} Toggle a breakpoint at a specific line number");
        Information($"{command + " <clear|cl>",-23} Clear all breakpoints");
    }
}
