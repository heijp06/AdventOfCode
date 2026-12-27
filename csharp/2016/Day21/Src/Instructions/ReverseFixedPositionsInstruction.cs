namespace Src.Instructions;

internal class ReverseFixedPositionsInstruction(int index1, int index2) : IInstruction
{
    public string Scramble(string password)
    {
        var part = password[index1..(index2 + 1)];
        return password.Replace(part, new string([.. part.Reverse()]));
    }

    public string Unscramble(string scrambled) => Scramble(scrambled);
}