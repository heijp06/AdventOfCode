namespace Debugger;

internal class Program
{
    static void Main(string[] args)
    {
        if (args.Length > 1)
            Console.Error.WriteLine("Usage: Debugger [Filename]");
        var debugger = new Debugger();
        if (args.Length == 1)
            debugger.Load(args[0]);
        debugger.Start();
    }
}
