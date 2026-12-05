namespace Src;

internal class Display
{
    private IDisplayState _state = Factory.Create();

    private interface IDisplayState
    {
        string Name { get; }
        int IntValue { get; }
        IDisplayState Append(char c);
        IDisplayState Backspace();
        IDisplayState Divide(char c);
        IDisplayState Multiply(char c);
        IDisplayState Octal();
        IDisplayState Replace(char oldChar, char newChar);
    }

    private static class Factory
    {
        private static readonly IDisplayState _initialState = new InitialState();
        public static IDisplayState Create() => _initialState;
        public static IDisplayState Create(char value) => value switch
        {
            '0' => _initialState,
            _ => new CharState(value),
        };
        public static IDisplayState Create(int value) => value switch
        {
            0 => _initialState,
            _ when value < 10 => new CharState((char)('0' + value)),
            _ => new IntState(value),
        };
        public static IDisplayState Create(string value) => value switch
        {
            "" or "0" => _initialState,
            _ when value.Length == 1 => new CharState(value[0]),
            _ => new StringState(value)
        };
    }

    private class InitialState : IDisplayState
    {
        public string Name => "Initial";
        public int IntValue => 0;
        public IDisplayState Append(char c) => Factory.Create(c - '0');
        public IDisplayState Backspace() => this;
        public IDisplayState Divide(char c) => this;
        public IDisplayState Multiply(char c) => this;
        public IDisplayState Octal() => this;
        public IDisplayState Replace(char oldChar, char newChar) => Append(newChar);
    }

    private class CharState(char value) : IDisplayState
    {
        private readonly char _value = value;
        public string Name => "Char";
        public int IntValue => _value - '0';
        public IDisplayState Append(char c) => Factory.Create(IntValue * 10 + c - '0');
        public IDisplayState Backspace() => Factory.Create();
        public IDisplayState Divide(char c) => Factory.Create(IntValue / (c - '0'));
        public IDisplayState Multiply(char c) => Factory.Create(IntValue * (c - '0'));
        public IDisplayState Octal() => Factory.Create(IntValue);
        public IDisplayState Replace(char oldChar, char newChar) => Factory.Create(newChar);
        public override bool Equals(object? obj)
            => obj is CharState other && other._value == _value;
        public override int GetHashCode() => _value.GetHashCode();
    }

    private class IntState(int value) : IDisplayState
    {
        private readonly int _value = value;
        public string Name => "Int";
        public int IntValue => _value;
        public IDisplayState Append(char c) => Factory.Create(_value * 10 + c - '0');
        public IDisplayState Backspace() => Factory.Create(_value / 10);
        public IDisplayState Divide(char c) => Factory.Create(_value / (c - '0'));
        public IDisplayState Multiply(char c) => Factory.Create(_value * (c - '0'));
        public IDisplayState Octal() => Factory.Create(Convert.ToString(_value, 8));
        public IDisplayState Replace(char oldChar, char newChar) =>
            Factory.Create(Convert.ToString(_value)).Replace(oldChar, newChar);
        public override bool Equals(object? obj)
            => obj is IntState other && other._value == _value;
        public override int GetHashCode() => _value.GetHashCode();
    }

    private class StringState(string value) : IDisplayState
    {
        private readonly string _value = value;
        public string Name => "String";
        public int IntValue => int.Parse(_value);
        public IDisplayState Append(char c) => Factory.Create(_value + c);
        public IDisplayState Backspace() => Factory.Create(_value[..^1]);
        public IDisplayState Divide(char c) => Factory.Create(IntValue).Divide(c);
        public IDisplayState Multiply(char c) => Factory.Create(IntValue).Multiply(c);
        public IDisplayState Octal() => Factory.Create(IntValue).Octal();
        public IDisplayState Replace(char oldChar, char newChar) => Factory.Create(_value.Replace(oldChar, newChar));
        public override bool Equals(object? obj) => obj is StringState other && other._value == _value;
        public override int GetHashCode() => _value.GetHashCode();
    }

    public int Value => _state.IntValue;
    public void Append(char c) => _state = _state.Append(c);
    public void Octal() => _state = _state.Octal();
    public void Backspace() => _state = _state.Backspace();
    public void Replace(char oldChar, char newChar) => _state = _state.Replace(oldChar, newChar);
    public void Multiply(char c) => _state = _state.Multiply(c);
    public void Divide(char c) => _state = _state.Divide(c);
    public override bool Equals(object? obj) => obj is Display other && _state == other._state;
    public override int GetHashCode() => _state.GetHashCode();
}
