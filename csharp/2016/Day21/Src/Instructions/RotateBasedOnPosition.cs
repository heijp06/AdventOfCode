namespace Src.Instructions;

internal class RotateBasedOnPosition(char letter) : IInstruction
{
    public string Scramble(string password)
    {
        var index = password.IndexOf(letter);
        return new RotateFixedAmountInstruction(-1 - index - (index >= 4 ? 1 : 0))
            .Scramble(password);
    }

    // index    %5  %8
    // 0 -> 1   1   1
    // 1 -> 3   3   3
    // 2 -> 5   0   5
    // 3 -> 7   2   7
    // 4 -> 10  0   2
    // 5 -> 12      4
    // 6 -> 14      6
    // 7 -> 16      0
    public string Unscramble(string scrambled)
    {
        var index = scrambled.IndexOf(letter);
        var newIndex = index / 2;
        if (index % 2 == 0)
        {
            newIndex = 3 + index / 2;
            if (newIndex == 3)
                newIndex = 7;
        }
        return new RotateFixedAmountInstruction(index - newIndex).Scramble(scrambled);
    }
}