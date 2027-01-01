using Lib.Extensions;
using Lib.TextWriters;
using System.Collections.Immutable;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public int Part1()
    {
        var steps = rows[1].Ints().First();
        var states = new Dictionary<(char, int), (int, int, char)>();
        for (int i = 3; i < rows.Count; i += 10)
        {
            var current = rows[i][9];

            var write = rows[i + 2].Ints().First();
            var move = rows[i + 3][27] == 'r' ? 1 : -1;
            var next = rows[i + 4][26];
            states[(current, 0)] = (write, move, next);

            write = rows[i + 6].Ints().First();
            move = rows[i + 7][27] == 'r' ? 1 : -1;
            next = rows[i + 8][26];
            states[(current, 1)] = (write, move, next);
        }

        var memory = new int[2 * steps + 1];
        var index = steps;
        var state = 'A';

        int min = index;
        int max = index;

        for (int i = 0; i < steps; i++)
        {
            //Dump();
            (memory[index], var delta, state) = states[(state, memory[index])];
            index += delta;
            min = Math.Min(min, index);
            max = Math.Max(max, index);
        }

        var result = 0;
        for (int i = min; i <= max; i++)
            result += memory[i];

        return result;

        void Dump()
        {
            using var writer = new ConsoleAndDebugWriter();
            for (int i = min; i <= max; i++)
                writer.Write(i == index ? state : ' ');
            writer.WriteLine();
            for (int i = min; i <= max; i++)
                writer.Write(memory[i]);
            writer.WriteLine();
        }
    }

    public int Part2()
    {
        return -1;
    }
}
