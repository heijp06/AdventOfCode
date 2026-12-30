using Debugger.Commands;
using Debugger.Styles;
using Lib.Computers;
using System.Collections.Immutable;

namespace Debugger;

internal class Debugger
{
    public ImmutableArray<ICommand> Commands { get; }
    public readonly HashSet<int> Breakpoints = [];
    public readonly Dictionary<int, string> Comments = [];
    private string? _file;
    private readonly IStyle _style = new Default();
    public Debugger()
    {
        Console.ForegroundColor = _style.Input;
        Banner();
        Computer = new Computer();
        _stepCommand = new StepCommand(this);
        Commands = [
            new HelpCommand(this),
            new QuitCommand(this),
            new LoadCommand(this),
            _stepCommand,
            new RunCommand(this),
            new BreakpointCommand(this),
            new StatisticsCommand(this),
            new CommentCommand(this),
            new InstructionCommand(this)
        ];
    }

    private void Banner()
    {
        Information("Coding challenge assembly debugger.");
        Information("Type \"help\" for help, \"quit\" to quit.");
    }

    public void Information(string? message = null)
    {
        var current = Console.ForegroundColor;
        Console.ForegroundColor = _style.Information;
        Console.WriteLine(message);
        Console.ForegroundColor = current;
    }

    public bool Stop { get; set; }

    public Computer Computer { get; }

    private readonly StepCommand _stepCommand;

    public void Error(string? message = null)
    {
        var current = Console.ForegroundColor;
        Console.ForegroundColor = _style.Error;
        Console.Error.WriteLine(message);
        Console.ForegroundColor = current;
    }

    public void Load(string file)
    {
        if (_file != file)
            Comments.Clear();
        _file = file;
        Computer.Load(File.ReadAllLines(file));
        DrawState();
    }

    public void Reload()
    {
        if (_file != null)
            Load(_file);
    }

    public void DrawState()
    {
        var current = Console.ForegroundColor;
        Console.ForegroundColor = _style.Computer;

        var computer = Computer.ToString();
        var dashes = new string('-', computer.Length);
        Console.WriteLine(dashes);
        Console.WriteLine(computer);
        Console.WriteLine(dashes);

        for (int i = 0; i < Computer.Instructions.Count; i++)
        {
            var breakpoint = Breakpoints.Contains(i) ? "+" : " ";
            var caret = i == Computer.PC ? ">" : " ";
            var instruction = Computer.Instructions[i];
            Console.Write($"{i,2} {breakpoint} {caret} ");
            Console.ForegroundColor = i == Computer.PC ? _style.CurrentLine : _style.Computer;
            Console.Write($"{instruction,-31} ");
            Console.ForegroundColor = _style.Computer;
            if (Comments.TryGetValue(i, out var comment))
            {
                Console.ForegroundColor = _style.Comment;
                Console.Write("# " + comment);
                Console.ForegroundColor = _style.Computer;
            }
            Console.WriteLine();
        }

        Console.WriteLine(dashes);

        Console.ForegroundColor = current;
    }
    public void Start()
    {
        while (!Stop)
        {
            Console.Write("> ");
            var input = Console.ReadLine()?.Trim() ?? string.Empty;
            var tokens = input.Split(' ').ToImmutableArray();
            var command = string.IsNullOrEmpty(input) ? _stepCommand : FindCommand(tokens);
            if (command != null)
                command.Execute(tokens);
            else
                Banner();
        }
    }
    public ICommand? FindCommand(ImmutableArray<string> tokens)
    {
        ICommand? command = null;
        if (tokens.Length > 0)
        {
            command = Commands.FirstOrDefault(
                command => command.Names.Any(name => name.Equals(tokens[0], StringComparison.OrdinalIgnoreCase)));
        }
        return command;
    }
    public void InsertInstruction(int line, string text)
    {
        Computer.InsertInstruction(line, text);
        var comments = Comments.Keys.Where(i => i >= line).OrderByDescending(i => i).ToImmutableArray();
        foreach (var comment in comments)
        {
            Comments[comment + 1] = Comments[comment];
            Comments.Remove(comment);
        }
        var breakpoints = Breakpoints.Where(i => i >= line).OrderByDescending(i => i).ToImmutableArray();
        foreach (var breakpoint in breakpoints)
        {
            Breakpoints.Add(breakpoint + 1);
            Breakpoints.Remove(breakpoint);
        }
    }

    public void RemoveInstruction(int line)
    {
        Computer.Instructions.RemoveAt(line);
        Comments.Remove(line);
        Breakpoints.Remove(line);
        var comments = Comments.Keys.Where(i => i >= line).OrderByDescending(i => i).ToImmutableArray();
        foreach (var comment in comments)
        {
            Comments[comment - 1] = Comments[comment];
            Comments.Remove(comment);
        }
        var breakpoints = Breakpoints.Where(i => i >= line).OrderByDescending(i => i).ToImmutableArray();
        foreach (var breakpoint in breakpoints)
        {
            Breakpoints.Add(breakpoint - 1);
            Breakpoints.Remove(breakpoint);
        }
        if (line < Computer.PC)
            Computer.PC--;
    }
}
