namespace Src.Arguments;

internal class RegisterA(Computer computer) : IArgument
{
    public int GetValue() => computer.A;
    public void SetValue(int value) => computer.A = value;
}
