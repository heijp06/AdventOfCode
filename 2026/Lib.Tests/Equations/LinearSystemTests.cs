using Lib.Equations;

namespace Lib.Tests.Equations;

[TestFixture]
internal class LinearSystemTests
{
    [Test]
    public void CoefficientAndValueHaveDifferentType()
    {
        // | 7  -3 | | a |   |  (9, 10) |
        // | 2   5 | | b | = | (26, -3) |
        // 
        // a = (3, 1); b = (4, -1);

        var system = new LinearSystem<long, char, Coordinate>
            .Builder()
            .AddEquation([(7, 'a'), (-3, 'b')], (9, 10))
            .AddEquation([(2, 'a'), (5, 'b')], (26, -3))
            .Build()
            .GaussianElimination();

        using (Assert.EnterMultipleScope())
        {
            Assert.That(system['a'], Is.EqualTo(new Coordinate(3, 1)));
            Assert.That(system['b'], Is.EqualTo(new Coordinate(4, -1)));
        }
    }

    [Test]
    public void RowsThatWereUsedToEliminateShouldNotBeEliminated()
    {
        // |  1 -1  0 | | a |   | -1 |
        // |  1  0  0 | | b | = |  1 |
        // | -1  0  1 | | c |   |  2 |
        //
        // a = 1, b = 2, c = 3

        var system = new LinearSystem
            .Builder()
            .AddEquation([(1, 'a'), (-1, 'b')], -1)
            .AddEquation([(1, 'a')], 1)
            .AddEquation([(-1, 'a'), (1, 'c')], 2)
            .Build()
            .GaussianElimination();

        using (Assert.EnterMultipleScope())
        {
            Assert.That(system['a'], Is.EqualTo(1));
            Assert.That(system['b'], Is.EqualTo(2));
            Assert.That(system['c'], Is.EqualTo(3));
        }
    }
}
