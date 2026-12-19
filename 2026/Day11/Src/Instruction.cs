namespace Src;

internal class Instruction(string description, Func<long, long> operation, Func<long, bool> condition)
{
    public override string ToString() => description;
    public long GetValue(long acc)
    {
        var value = condition(acc) ? operation(acc) : acc;
        return value;
    }
}
