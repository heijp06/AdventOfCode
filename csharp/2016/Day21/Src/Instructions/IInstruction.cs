namespace Src.Instructions;

internal interface IInstruction
{
    string Scramble(string password);
    string Unscramble(string scrambled);
}
