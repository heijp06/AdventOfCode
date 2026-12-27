using System.Text;

namespace Src.Instructions;

internal class RotateFixedAmountInstruction(int amount) : IInstruction
{
    public StringBuilder Scramble(StringBuilder sb)
    {
        amount = ((amount % sb.Length) + sb.Length) % sb.Length;
        var s = sb.ToString();
        return new StringBuilder()
            .Append(s[amount..])
            .Append(s[..amount]);
    }

    public StringBuilder Unscramble(StringBuilder sb) => new RotateFixedAmountInstruction(-amount)
        .Scramble(sb);
}