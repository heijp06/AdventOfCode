namespace Src;

public class Password
{
    private readonly string _seed;

    public Password(string seed)
    {
        _seed = seed;
    }

    public char this[long index] => Get(index);

    private char Get(long index)
    {
        var seed = _seed.Length;

        if (index < seed)
            return _seed[(int)index];

        var k = 2 * (index + 1 - seed);
        var d = (long)Math.Sqrt(1 + 4 * k);
        var step = (d - 1) / 2;
        if (index > seed + step * (step + 1) / 2 - 1)
            step++;

        var stepIndex = seed + step * (step + 1) / 2 - index - 1;

        return Get(stepIndex + step - 1);
    }
}
