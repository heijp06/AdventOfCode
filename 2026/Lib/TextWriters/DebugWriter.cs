using System.Diagnostics;
using System.Text;

public class DebugWriter : TextWriter
{
    public override Encoding Encoding => Encoding.Default;

    public override void Write(char value) => Debug.Write(value);
}
