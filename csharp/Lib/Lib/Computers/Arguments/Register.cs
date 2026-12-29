namespace Lib.Computers.Arguments;

internal class Register : IArgument
{
    private readonly Computer _computer;
    private readonly char _name;

    public Register(Computer computer, char name)
    {
        _computer = computer;
        _name = name;
        _computer[name] = 0;
    }

    public int GetValue() => _computer[_name];
    public void SetValue(int value) => _computer[_name] = value;
    public override string ToString() => $"{_name}={_computer[_name]}";
}
