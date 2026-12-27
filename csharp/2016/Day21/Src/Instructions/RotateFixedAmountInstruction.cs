namespace Src.Instructions;

internal class RotateFixedAmountInstruction(int amount) : IInstruction
{
    public string Scramble(string password)
    {
        amount = ((amount % password.Length) + password.Length) % password.Length;
        return password[amount..] + password[..amount];
    }

    public string Unscramble(string scrambled) => new RotateFixedAmountInstruction(-amount)
        .Scramble(scrambled);
}