namespace Debugger.Styles;

internal class Default : IStyle
{
    public ConsoleColor Input => ConsoleColor.Yellow;
    public ConsoleColor Error => ConsoleColor.Red;
    public ConsoleColor Information => ConsoleColor.Blue;
    public ConsoleColor Computer => ConsoleColor.Gray;
    public ConsoleColor CurrentLine => ConsoleColor.White;
    public ConsoleColor Comment => ConsoleColor.Green;
}
