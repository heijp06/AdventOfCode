using System.Text;

namespace Src.Instructions;

internal class ReverseFixedPositionsInstruction(int index1, int index2) : IInstruction
{
    public StringBuilder Scramble(StringBuilder sb)
    {
        var s = sb.ToString();
        var part = s[index1..(index2 + 1)];
        return sb.Replace(part, [.. part.Reverse()]);
    }

    public StringBuilder Unscramble(StringBuilder sb) => Scramble(sb);
}