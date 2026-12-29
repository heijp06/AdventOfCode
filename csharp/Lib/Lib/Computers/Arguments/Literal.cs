namespace Lib.Computers.Arguments;

internal class Literal(int value) : IArgument
{
    public int GetValue() => value;
    public void SetValue(int value)
    {
    }
    public override string ToString() => value.ToString();
}
