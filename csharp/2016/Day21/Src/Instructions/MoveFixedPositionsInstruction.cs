using System.Text;

namespace Src.Instructions;

internal class MoveFixedPositionsInstruction(int index1, int index2) : IInstruction
{
    public StringBuilder Scramble(StringBuilder sb)
    {
        var c = sb[index1];
        return sb.Remove(index1, 1).Insert(index2, c);
    }

    public StringBuilder Unscramble(StringBuilder sb) => new MoveFixedPositionsInstruction(index2, index1)
        .Scramble(sb);
}