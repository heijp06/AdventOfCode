namespace Lib.Computers.Instructions;

public interface IInstruction
{
    void Execute();
    IInstruction Toggle();
}
