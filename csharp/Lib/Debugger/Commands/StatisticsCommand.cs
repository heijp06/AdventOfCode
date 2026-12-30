using System.Collections.Immutable;

namespace Debugger.Commands;

internal class StatisticsCommand(Debugger debugger) : Command(debugger)
{
    public override IReadOnlyList<string> Names => ["stat"];
    public override string Description => "Provide statistics";
    public override void Execute(ImmutableArray<string> tokens)
    {
        List<string> lines = [];
        lines.Add("ins | count");
        foreach (var (name, count) in Computer.Statistics.GetCallCounts())
        {
            lines.Add($"{name} | {count}");
        }
        var length = lines.Max(line => line.Length) + 4;
        var dashes = new string('-', length);
        Information(dashes);
        for (var i = 0; i < lines.Count; i++)
        {
            var line = lines[i];
            var pad = new string(' ', length - 4 - line.Length);
            if (i == 1)
                Information(dashes);
            Information($"| {line}{pad} |");
        }
        Information(dashes);
    }
}
