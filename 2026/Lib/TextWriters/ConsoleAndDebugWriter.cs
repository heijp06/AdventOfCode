using System.Text;

namespace Lib.TextWriters;

internal class ConsoleAndDebugWriter : TextWriter
{
    private readonly TextWriter _writer = new CompositeWriter(Console.Out, new DebugWriter());

    public override Encoding Encoding => _writer.Encoding;

    public override void Write(char value) => _writer.Write(value);
}
