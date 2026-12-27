namespace Src.Instructions;

internal class RotateBasedOnPosition(char letter) : IInstruction
{
    public string Scramble(string password)
    {
        var index = password.IndexOf(letter);
        return new RotateFixedAmountInstruction(-1 - index - (index >= 4 ? 1 : 0))
            .Scramble(password);
    }

    public string Unscramble(string scrambled)
    {
        throw new NotImplementedException();
    }
}