using Lib.Computers;

namespace Lib.Tests.Computers;

internal class ComputerTests
{
    [Test]
    public void Test1()
    {
        var computer = Computer.Parse(
        [
            "cpy 2 a",
            "tgl a",
            "tgl a",
            "tgl a",
            "cpy 1 a",
            "dec a",
            "dec a"
        ]);
        computer.Run();

        Assert.That(computer['a'], Is.EqualTo(3));
    }

    [Test]
    public void ExampleDay12()
    {
        var computer = Computer.Parse([
            "cpy 41 a",
            "inc a",
            "inc a",
            "dec a",
            "jnz a 2",
            "dec a"
        ]);
        computer.Run();

        Assert.That(computer['a'], Is.EqualTo(42));
    }

    [Test]
    public void ProgramCounterIsIncreasedBeforeToggle()
    {
        var computer = Computer.Parse([
            "cpy 1 a",
            "tgl a",
            "inc a",
        ]);
        computer.Run();

        Assert.That(computer['a'], Is.EqualTo(0));
    }

    [Test]
    public void RangeCheck()
    {
        var computer = Computer.Parse([
            "cpy -1 a",
            "tgl a",
            "inc a",
            "inc a",
            "tgl a",
        ]);
        computer.Run();

        Assert.That(computer['a'], Is.EqualTo(1));
    }

    [Test]
    public void AllowNegativeLiterals()
    {
        var computer = Computer.Parse([
            "cpy 0 a",
            "cpy -1 a"
        ]);
        computer.Run();

        Assert.That(computer['a'], Is.EqualTo(-1));
    }
}
