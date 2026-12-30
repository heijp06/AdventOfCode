namespace Lib.Computers.Instructions;

public interface IInstruction
{
    string Name { get; }
    void Execute();
    IInstruction Toggle();
}
