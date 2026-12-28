namespace Src.Instructions;

internal interface IInstruction
{
    void Execute();
    IInstruction Toggle();
}
