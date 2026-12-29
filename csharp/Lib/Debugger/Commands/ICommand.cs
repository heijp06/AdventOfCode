using System.Collections.Immutable;

namespace Debugger.Commands;

internal interface ICommand
{
    IReadOnlyList<string> Names { get; }
    string Description { get; }
    void Execute(ImmutableArray<string> tokens);
    void Help(ImmutableArray<string> tokens);
}
