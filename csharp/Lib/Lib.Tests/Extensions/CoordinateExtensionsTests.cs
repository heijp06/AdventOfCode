using Lib.Extensions;

namespace Lib.Tests.Extensions;

[TestFixture]
internal class CoordinateExtensionsTests
{
    [Test]
    public void Translate() => Assert.That((1, 2).Translate((3, 4)), Is.EqualTo((4, 6)));
    [Test]
    public void Rotate90() => Assert.That((1, 2).Rotate90(), Is.EqualTo((-2, 1)));
    [Test]
    public void Rotate180() => Assert.That((1, 2).Rotate180(), Is.EqualTo((-1, -2)));
    [Test]
    public void Rotate270() => Assert.That((1, 2).Rotate270(), Is.EqualTo((2, -1)));
    [Test]
    public void Flip() => Assert.That((1, 2).Flip(), Is.EqualTo((2, 1)));
    [Test]
    public void Identity() => Assert.That((1, 2).Flip(), Is.EqualTo((2, 1)));
}
