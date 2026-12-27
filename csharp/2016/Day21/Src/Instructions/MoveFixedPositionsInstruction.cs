namespace Src.Instructions;

internal class MoveFixedPositionsInstruction(int index1, int index2) : IInstruction
{
    public string Scramble(string password)
    {
        var c = password[index1];
        return password.Remove(index1, 1).Insert(index2, c.ToString());
    }

    public string Unscramble(string scrambled) => new MoveFixedPositionsInstruction(index2, index1)
        .Scramble(scrambled);
}