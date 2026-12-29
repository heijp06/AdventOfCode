using Debugger.Commands;
using Debugger.Styles;
using Lib.Computers;
using System.Collections.Immutable;

namespace Debugger;

internal class Debugger
{
    private readonly Computer _computer;
    public ImmutableArray<ICommand> Commands { get; }
    private readonly IStyle _style = new Default();
    public Debugger()
    {
        Banner();
        _computer = new Computer();
        Commands = [
            new HelpCommand(this),
            new QuitCommand(this),
            new LoadCommand(this)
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

    public void Error(string? message = null)
    {
        var current = Console.ForegroundColor;
        Console.ForegroundColor = _style.Error;
        Console.Error.WriteLine(message);
        Console.ForegroundColor = current;
    }

    public void Load(string file)
    {
        _computer.Load(File.ReadAllLines(file));
    }

    public void Start()
    {
        while (!Stop)
        {
            Console.Write("> ");
            var input = Console.ReadLine()?.Trim() ?? string.Empty;
            var tokens = input.Split(' ').ToImmutableArray();
            var command = FindCommand(tokens);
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
}
