using System.Text;

namespace Src.Instructions;

internal class RotateBasedOnPosition(char letter) : IInstruction
{
    public StringBuilder Scramble(StringBuilder sb)
    {
        var s = sb.ToString();
        var i = s.IndexOf(letter);
        return new RotateFixedAmountInstruction(-1 - i - s.Length >= 4 ? 1 : 0)
            .Scramble(sb);
    }

    public StringBuilder Unscramble(StringBuilder sb)
    {
        throw new NotImplementedException();
    }
}