namespace Lib.Computers.Arguments;

internal class RegisterC(Computer computer) : IArgument
{
    public int GetValue() => computer.C;
    public void SetValue(int value) => computer.C = value;
    public override string ToString() => "C=" + computer.C;
}
