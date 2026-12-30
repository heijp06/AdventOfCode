using System.Collections.Immutable;

namespace Debugger.Commands;

internal class CommentCommand(Debugger debugger) : Command(debugger)
{
    public override IReadOnlyList<string> Names => ["comment", "cmt", "#"];
    public override string Description => "Add a comment";
    public override void Execute(ImmutableArray<string> tokens)
    {
        if (tokens.Length == 1)
            Comments.Remove(Computer.PC);
        else if (int.TryParse(tokens[1], out var line))
        {
            if (line < 0 || line >= Instructions.Count)
                return;

            if (tokens.Length == 2)
                Comments.Remove(line);
            else
                Comments[line] = string.Join(' ', tokens[2..]);
        }
        else if ((tokens[1] == "cl" || tokens[1] == "clear") && tokens.Length == 2)
            Comments.Clear();
        else
            Comments[Computer.PC] = string.Join(' ', tokens[1..]);
        Debugger.DrawState();
    }
    public override void Help(ImmutableArray<string> tokens)
    {
        ShowCommandHelp(tokens[0], [
            ("[comment]", "Remove, add or replace comment add the current line"),
            ("<number> [comment]", "Remove, add or replace a comment at the given line number"),
            ("<clear|cl>", "Clear all comments"),
        ]);
    }
}
