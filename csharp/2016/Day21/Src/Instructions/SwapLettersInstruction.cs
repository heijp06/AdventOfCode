using System.Text;

namespace Src.Instructions;

internal class SwapLettersInstruction(char letter1, char letter2) : IInstruction
{
    public StringBuilder Scramble(StringBuilder sb)
    {
        var s = sb.ToString();
        return new SwapFixedPositionsInstruction(s.IndexOf(letter1), s.IndexOf(letter2)).Scramble(sb);
    }

    public StringBuilder Unscramble(StringBuilder sb) => Scramble(sb);
}