namespace Debugger.Styles;

internal class Default : IStyle
{
    public ConsoleColor Error => ConsoleColor.Red;
    public ConsoleColor Information => ConsoleColor.Blue;
}
