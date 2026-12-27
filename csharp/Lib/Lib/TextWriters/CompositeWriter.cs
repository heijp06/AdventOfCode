using System.Text;

namespace Lib.TextWriters;

public class CompositeWriter : TextWriter
{
    private readonly TextWriter[] _writers;

    public CompositeWriter(params TextWriter[] writers)
    {
        ArgumentNullException.ThrowIfNull(writers);
        _writers = writers;
    }

    public override Encoding Encoding => _writers.First().Encoding;

    public override void Write(char value)
    {
        foreach (var writer in _writers)
            writer.Write(value);
    }
}
