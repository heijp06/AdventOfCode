using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        var commands = Parse();

        return -1;
    }

    public int Part2()
    {
        return -1;
    }

    private ImmutableList<Action<Display>> Parse()
    {
        return [
            .. rows[0]
            .Split(' ')
            .Select(ToButton)];
    }

    private Action<Display> ToButton(string s) => s switch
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
