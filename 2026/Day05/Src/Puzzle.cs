using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        return Solve(true);
    }

    public int Part2()
    {
        return Solve(false);
    }

    private int Solve(bool part1 = true)
    {
        var commands = Parse();
        HashSet<Display> current = [Display.Instance];
        HashSet<Display> displays = [Display.Instance];

        for (var i = 0; !part1 || i < 3; i++)
        {
            HashSet<Display> next = [.. current
                .SelectMany(display => commands.Select(command => command(display))
                .Where(display => !displays.Contains(display)))];
            if (next.Count == 0)
                break;
            current = next;
            displays.UnionWith(current);
        }

        return displays
            .Select(d => d.Value)
            .Distinct()
            .Sum();
    }

    private ImmutableList<Func<Display, Display>> Parse()
    {
        return [
            .. rows[0]
            .Split(' ')
            .Select(ToButton)];
    }

    private Func<Display, Display> ToButton(string s) => s switch
    {
        "[oct]" => d => d.Octal(),
        "[bksp]" => d => d.Backspace(),
        _ when s.Length == 3 => d => d.Append(s[1]),
        _ when s.Length == 6 => d => d.Replace(s[1], s[4]),
        _ when s[1] == '*' => d => d.Multiply(s[2]),
        _ when s[1] == '/' => d => d.Divide(s[2]),
        _ => throw new NotImplementedException(s)
    };
}
