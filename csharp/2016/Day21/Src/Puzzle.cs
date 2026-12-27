using Lib;
using Src.Instructions;
using System.Collections.Immutable;
using System.Text;

namespace Src;

public class Puzzle(ImmutableList<string> rows)
{
    public string Part1(string? password = null)
    {
        return rows
            .Select(Parse)
            .Aggregate(new StringBuilder(password ?? "abcdefgh"), (acc, instruction) => instruction.Scramble(acc))
            .ToString();
    }

    public string Part2(string? scrambled = null)
    {
        return rows
            .Reverse()
            .Select(Parse)
            .Aggregate(new StringBuilder(scrambled ?? "fbgdceah"), (acc, instruction) => instruction.Unscramble(acc))
            .ToString();
    }

    private IInstruction Parse(string row)
    {
        ImmutableList<int> ints = [.. row.Ints()];
        switch (ints.Count)
        {
            case 0:
                var parts = row.Split(' ');
                return parts[0] == "swap"
                    ? new SwapLettersInstruction(parts[2][0], parts[5][0])
                    : new RotateBasedOnPosition(parts[6][0]);
            case 1:
                return row[7] == 'r'
                    ? new RotateFixedAmountInstruction(-ints[0])
                    : new RotateFixedAmountInstruction(ints[0]);
            default:
                return row[0] switch
                {
                    's' => new SwapFixedPositionsInstruction(ints[0], ints[1]),
                    'r' => new ReverseFixedPositionsInstruction(ints[0], ints[1]),
                    _ => new MoveFixedPositionsInstruction(ints[0], ints[1])
                };
        }
    }
}
