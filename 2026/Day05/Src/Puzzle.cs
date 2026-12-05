using System.Collections.Immutable;
using System.Diagnostics;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        var commands = Parse();
        HashSet<Display> displays = [Display.Instance];
        HashSet<Display> current = [Display.Instance];
        HashSet<Display> next = [];

        for (int i = 0; i < 3; i++)
        {
            Debug.WriteLine(string.Join(Environment.NewLine, current.Select(d => d.Value).Distinct().OrderBy(i => i).ToString()));
            foreach (var display in current)
            {
                foreach (var command in commands)
                {
                    next.Add(command(display));
                }
            }
            displays.UnionWith(next);
            (current, next) = (next, current);
            next.Clear();
        }

        Debug.WriteLine(string.Join(Environment.NewLine, current.Select(d => d.Value).Distinct().OrderBy(i => i).ToString()));

        return displays
            .Select(d => d.Value)
            .Distinct()
            .Sum();
    }

    public int Part2()
    {
        return -1;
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
