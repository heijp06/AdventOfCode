using Lib.Computers;
using System.Collections.Immutable;

namespace Debugger.Commands;

internal abstract class Command(Debugger debugger) : ICommand
{
    public abstract IReadOnlyList<string> Names { get; }
    public abstract string Description { get; }
    protected Debugger Debugger { get; } = debugger;
    protected Computer Computer { get; } = debugger.Computer;
    protected HashSet<int> Breakpoints { get; } = debugger.Breakpoints;
    public abstract void Execute(ImmutableArray<string> tokens);
    public virtual void Help(ImmutableArray<string> tokens) =>
        Debugger.Information($"There is no specific help for {tokens[0]}");
    protected void Error(string? message = null) => Debugger.Error(message);
    protected void Information(string? message = null) => Debugger.Information(message);
}
