using Lib.Extensions;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public string Part1()
    {
        return Solve(0);
    }

    public string Part2()
    {
        return Solve(100000000000000);
    }

    private string Solve(long add)
    {
        var seed = rows[0].Split(" ")[1];
        var start = rows[1].Ints().First();
        var length = rows[2].Ints().First();

        var password = new Password(seed);

        var list = new List<char>();
        for (int i = 0; i < length; i++)
            list.Add(password[add + start + i - 1]);

        return new string([.. list]);
    }
}
