namespace Lib.Computers.Arguments;

internal class RegisterD(Computer computer) : IArgument
{
    public int GetValue() => computer.D;
    public void SetValue(int value) => computer.D = value;
    public override string ToString() => "D=" + computer.D;
}
