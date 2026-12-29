namespace Lib.Computers.Arguments;

internal class RegisterB(Computer computer) : IArgument
{
    public int GetValue() => computer.B;
    public void SetValue(int value) => computer.B = value;
    public override string ToString() => "B=" + computer.B;
}
