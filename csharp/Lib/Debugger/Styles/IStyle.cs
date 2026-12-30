namespace Debugger.Styles;

internal interface IStyle
{
    ConsoleColor Input { get; }
    ConsoleColor Error { get; }
    ConsoleColor Information { get; }
    ConsoleColor Computer { get; }
    ConsoleColor CurrentLine { get; }
    ConsoleColor Comment { get; }
}
