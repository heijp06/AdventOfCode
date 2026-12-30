namespace Lib.Computers;

public class Statistics
{
    private readonly Dictionary<string, int> _callCount = [];
    public int GetInstructionCallCount(string name) => _callCount.GetValueOrDefault(name);
    public void InstructionCalled(string name) => _callCount[name] = GetInstructionCallCount(name) + 1;
}
