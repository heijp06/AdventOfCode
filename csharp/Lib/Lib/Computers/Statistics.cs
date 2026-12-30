namespace Lib.Computers;

public class Statistics
{
    private readonly Dictionary<string, int> _callCount = [];
    public int GetCallCount(string name) => _callCount.GetValueOrDefault(name);
    public IEnumerable<(string, int)> GetCallCounts()
    {
        foreach (var (name, count) in _callCount.OrderBy(kvp => kvp.Key))
            yield return (name, count);
    }
    public void InstructionCalled(string name) => _callCount[name] = GetCallCount(name) + 1;
    public void AddInstruction(string name)
    {
        if (!_callCount.ContainsKey(name))
            _callCount[name] = 0;
    }
    internal void Clear() => _callCount.Clear();
}
