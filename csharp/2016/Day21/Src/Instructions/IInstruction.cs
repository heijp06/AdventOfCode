using System.Text;

namespace Src.Instructions;

internal interface IInstruction
{
    StringBuilder Scramble(StringBuilder sb);
    StringBuilder Unscramble(StringBuilder sb);
}
