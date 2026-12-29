using Debugger.Commands;
using Lib.Computers;
using System.Collections.Immutable;

namespace Debugger;

internal class Debugger
{
    private readonly Computer _computer;

    public ImmutableArray<Commands.ICommand> Commands { get; }

    public Debugger()
    {
        Console.WriteLine("Coding challenge assembly debugger.");
        Console.WriteLine("Type \"help\" for help, \"quit\" to quit.");
        _computer = new Computer();
        Commands = [
            new QuitCommand(this)
        ];
    }

    public bool Stop { get; set; }

    public void Error(string message) => Console.Error.WriteLine(message);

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
            if (tokens.Length > 0)
            {
                var command = Commands.FirstOrDefault(
                    command => command.Names.Any(name => name.Equals(tokens[0], StringComparison.OrdinalIgnoreCase)));
                command?.Execute(tokens);
            }
        }
    }
}
