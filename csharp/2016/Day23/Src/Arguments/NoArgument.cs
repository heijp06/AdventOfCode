namespace Src.Arguments;

internal class NoArgument : IArgument
{
    public int GetValue() => throw new NotSupportedException();
    public void SetValue(int value) => throw new NotSupportedException();
}
