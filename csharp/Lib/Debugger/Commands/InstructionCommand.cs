using System.Collections.Immutable;

namespace Debugger.Commands;

internal class InstructionCommand(Debugger debugger) : Command(debugger)
{
    public override IReadOnlyList<string> Names => ["insert", "instruction", "ins", "i"];
    public override string Description => "Insert, remove or clear an instructions";
    public override void Execute(ImmutableArray<string> tokens)
    {
        try
        {
            if (tokens.Length == 1)
            {
                if (!Remove(Computer.PC))
                    return;
            }
            else if ((tokens[1] == "clear" || tokens[1] == "cl") && tokens.Length == 2)
            {
                Breakpoints.Clear();
                Comments.Clear();
                Computer.Clear();
            }
            else if (int.TryParse(tokens[1], out var line))
            {
                if (line < 0 || line > Instructions.Count)
                    return;
                if (tokens.Length == 2)
                {
                    if (!Remove(line))
                        return;
                }
                else
                    Debugger.InsertInstruction(line, string.Join(' ', tokens[2..]));
            }
            else
                Debugger.InsertInstruction(Computer.PC, string.Join(' ', tokens[1..]));
        }
        catch (Exception exception)
        {
            Error(exception.Message);
            return;
        }
        Debugger.DrawState();
    }

    private bool Remove(int index)
    {
        if (index == Instructions.Count - 1)
        {
            Error("Cannot remove last line");
            return false;
        }
        Debugger.RemoveInstruction(index);
        return true;
    }

    public override void Help(ImmutableArray<string> tokens)
    {
        ShowCommandHelp(tokens[0], [
            ("", "Insert or remove an instruction at the current line"),
            ("<number>", "Insert or remove an instruction at a specific line number"),
            ("<clear|cl>", "Clear all instructions")
        ]);
    }
}
