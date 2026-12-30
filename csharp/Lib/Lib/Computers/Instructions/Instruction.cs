namespace Lib.Computers.Instructions;

internal abstract class Instruction(Computer computer) : IInstruction
{
    public abstract string Name { get; }
    protected Computer Computer { get; } = computer;
    public void Execute()
    {
        Computer.Statistics.InstructionCalled(Name);
        DoExecute();
    }
    public abstract IInstruction Toggle();
    protected abstract void DoExecute();
}
