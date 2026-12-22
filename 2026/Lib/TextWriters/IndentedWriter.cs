using System.Text;

namespace Lib.TextWriters;

public class IndentedWriter : TextWriter
{
    private readonly int _amount;
    private int _indent;
    private bool _writeIndent = true;
    private readonly TextWriter _writer;
    public override Encoding Encoding => _writer.Encoding;
    public IndentedWriter(TextWriter writer, int indent = 2)
    {
        _writer = writer;
        _amount = indent;
    }

    public void Indent() => _indent += _amount;
    public void Dedent() => _indent = Math.Max(0, _indent - _amount);
    public override void Write(char value)
    {
        if (_writeIndent && value != '\n')
            for (int i = 0; i < _indent; i++)
                _writer.Write(' ');
        _writeIndent = value == '\n';
        _writer.Write(value);
    }
}
