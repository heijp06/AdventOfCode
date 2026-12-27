using System.Collections.Immutable;

namespace Lib;

public class Input
{
    public static ImmutableList<string> Rows(string appName = "App")
    {
        var dir = Path.GetDirectoryName(AppContext.BaseDirectory);

        while (!string.Equals(appName, Path.GetFileName(dir), StringComparison.OrdinalIgnoreCase))
        {
            dir = Path.GetDirectoryName(dir);
            if (dir == null)
                throw new InvalidOperationException();
        }

        dir = Path.GetDirectoryName(dir) ?? string.Empty;
        var day = Path.GetFileName(dir);
        dir = Path.GetDirectoryName(dir) ?? string.Empty;
        var year = Path.GetFileName(dir);

        var pathToInput = Path.Combine(dir, "..", "..", "data", year, day + ".txt");

        return [.. File.ReadAllLines(pathToInput)];
    }
}
