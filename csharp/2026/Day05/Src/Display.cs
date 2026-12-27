namespace Src;

public class Display
{
    private interface IDisplayState
    {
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
        private static readonly IDisplayState _overflowState = new OverflowState();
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
            _ when value > 9999 => _overflowState,
            _ => new IntState(value),
        };
        public static IDisplayState Create(string value) => value switch
        {
            "" or "0" => _initialState,
            _ when value.Length == 1 => new CharState(value[0]),
            _ when value.Length > 4 => _overflowState,
            _ => new StringState(value)
        };
    }

    private class InitialState : IDisplayState
    {
        public int IntValue => 0;
        public IDisplayState Append(char c) => Factory.Create(c);
        public IDisplayState Backspace() => this;
        public IDisplayState Divide(char c) => this;
        public IDisplayState Multiply(char c) => this;
        public IDisplayState Octal() => this;
        public IDisplayState Replace(char oldChar, char newChar) => Factory.Create(newChar);
        public override string ToString() => "ZERO";
    }

    private class CharState(char value) : IDisplayState
    {
        private readonly char _value = value;
        public int IntValue => _value - '0';
        public IDisplayState Append(char c) => Factory.Create(IntValue * 10 + c - '0');
        public IDisplayState Backspace() => Factory.Create();
        public IDisplayState Divide(char c) => Factory.Create(IntValue / (c - '0'));
        public IDisplayState Multiply(char c) => Factory.Create(IntValue * (c - '0'));
        public IDisplayState Octal() => _value switch
        {
            '8' => Factory.Create("10"),
            '9' => Factory.Create("11"),
            _ => this,
        };
        public IDisplayState Replace(char oldChar, char newChar) => Factory.Create(newChar);
        public override bool Equals(object? obj)
            => obj is CharState other && other._value == _value;
        public override int GetHashCode() => _value.GetHashCode();
        public override string ToString() => $"'{_value}'";
    }

    private class IntState(int value) : IDisplayState
    {
        private readonly int _value = value;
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
        public override string ToString() => _value.ToString();
    }

    private class StringState(string value) : IDisplayState
    {
        private readonly string _value = value;
        public int IntValue => int.Parse(_value);
        public IDisplayState Append(char c) => Factory.Create(_value + c);
        public IDisplayState Backspace() => Factory.Create(_value[..^1]);
        public IDisplayState Divide(char c) => Factory.Create(IntValue).Divide(c);
        public IDisplayState Multiply(char c) => Factory.Create(IntValue).Multiply(c);
        public IDisplayState Octal() => Factory.Create(IntValue).Octal();
        public IDisplayState Replace(char oldChar, char newChar) => Factory.Create(_value.Replace(oldChar, newChar));
        public override bool Equals(object? obj) => obj is StringState other && other._value == _value;
        public override int GetHashCode() => _value.GetHashCode();
        public override string ToString() => $"\"{_value}\"";
    }

    private class OverflowState() : IDisplayState
    {
        public int IntValue => 0;
        public IDisplayState Append(char c) => this;
        public IDisplayState Backspace() => this;
        public IDisplayState Divide(char c) => this;
        public IDisplayState Multiply(char c) => this;
        public IDisplayState Octal() => this;
        public IDisplayState Replace(char oldChar, char newChar) => this;
        public override string ToString() => $"OVERFLOW";
    }

    private Display(IDisplayState state)
    {
        _state = state;
    }
    private readonly IDisplayState _state = Factory.Create();
    public static Display Instance { get; } = new(Factory.Create());
    public int Value => _state.IntValue;
    public Display Append(char c) => new(_state.Append(c));
    public Display Octal() => new(_state.Octal());
    public Display Backspace() => new(_state.Backspace());
    public Display Replace(char oldChar, char newChar) => new(_state.Replace(oldChar, newChar));
    public Display Multiply(char c) => new(_state.Multiply(c));
    public Display Divide(char c) => new(_state.Divide(c));
    public override bool Equals(object? obj) => obj is Display other && _state.Equals(other._state);
    public override int GetHashCode() => _state.GetHashCode();
    public override string ToString() => _state.ToString() ?? string.Empty;
}
