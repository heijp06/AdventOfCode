namespace Src.Instructions;

internal class SwapLettersInstruction(char letter1, char letter2) : IInstruction
{
    public string Scramble(string password)
    {
        return new SwapFixedPositionsInstruction(password.IndexOf(letter1), password.IndexOf(letter2))
            .Scramble(password);
    }

    public string Unscramble(string scrambled) => Scramble(scrambled);
}