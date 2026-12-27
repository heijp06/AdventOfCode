using System.Text;

namespace Src.Instructions;

internal class SwapFixedPositionsInstruction(int index1, int index2) : IInstruction
{
    public string Scramble(string password)
    {
        var sb = new StringBuilder(password);
        (sb[index1], sb[index2]) = (sb[index2], sb[index1]);
        return sb.ToString();
    }

    public string Unscramble(string scrambled) => Scramble(scrambled);
}