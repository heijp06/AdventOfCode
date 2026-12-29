namespace Lib.Computers.Arguments;

internal class RegisterA(Computer computer) : IArgument
{
    public int GetValue() => computer.A;
    public void SetValue(int value) => computer.A = value;
    public override string ToString() => "A=" + computer.A;
}
