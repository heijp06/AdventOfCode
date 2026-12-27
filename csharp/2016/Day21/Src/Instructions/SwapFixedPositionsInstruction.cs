using System.Text;

namespace Src.Instructions;

internal class SwapFixedPositionsInstruction(int index1, int index2) : IInstruction
{
    public StringBuilder Scramble(StringBuilder sb)
    {
        (sb[index1], sb[index2]) = (sb[index2], sb[index1]);
        return sb;
    }

    public StringBuilder Unscramble(StringBuilder sb) => Scramble(sb);
}