using Lib.Graphs;

namespace Lib.Tests;

[TestFixture]
public class GraphTests
{
    // A-2-B-2-C
    // |\     /|
    // 3 1   2 1
    // |  \ /  |
    // D   E   F
    // |  / \  |
    // 1 6   6 2
    // |/     \|
    // G-2-H-2-I
    private readonly Graph<char, int> _graph = new Graph
        .Builder()
        .AddEdge('A', 'B', 2)
        .AddEdge('A', 'D', 3)
        .AddEdge('A', 'E', 1)
        .AddEdge('B', 'C', 2)
        .AddEdge('C', 'E', 2)
        .AddEdge('C', 'F', 1)
        .AddEdge('D', 'G', 1)
        .AddEdge('E', 'G', 6)
        .AddEdge('E', 'I', 6)
        .AddEdge('F', 'I', 2)
        .AddEdge('G', 'H', 2)
        .AddEdge('H', 'I', 2)
        .ToGraph();

    [Test]
    public void AllNodesAreCreated()
    {
        Assert.That(_graph.Nodes.Select(n => n.Key), Is.EqualTo("ABCDEFGHI"));
    }

    [TestCase('A', 3)]
    [TestCase('B', 2)]
    [TestCase('C', 3)]
    [TestCase('D', 2)]
    [TestCase('E', 4)]
    [TestCase('F', 2)]
    [TestCase('G', 3)]
    [TestCase('H', 2)]
    [TestCase('I', 3)]
    public void EdgeCountsPerNode(char key, int count)
    {
        Assert.That(_graph[key].Edges, Has.Count.EqualTo(count));
    }


    [TestCase('A', 'B', 2)]
    [TestCase('A', 'D', 3)]
    [TestCase('A', 'E', 1)]
    [TestCase('B', 'C', 2)]
    [TestCase('C', 'E', 2)]
    [TestCase('C', 'F', 1)]
    [TestCase('D', 'G', 1)]
    [TestCase('E', 'G', 6)]
    [TestCase('E', 'I', 6)]
    [TestCase('F', 'I', 2)]
    [TestCase('G', 'H', 2)]
    [TestCase('H', 'I', 2)]
    public void EdgesPerNode(char key, char keyOther, int weight)
    {
        Assert.Multiple(() =>
        {
            Assert.That(_graph[key].Edges.TryGetValue(keyOther, out var edge), Is.True, $"{key} -> {keyOther}");
            Assert.That(edge!.Weight, Is.EqualTo(weight), $"{key} -> {keyOther}");
            Assert.That(_graph[keyOther].Edges.TryGetValue(key, out edge), Is.True, $"{keyOther} -> {key}");
            Assert.That(edge!.Weight, Is.EqualTo(weight), $"{keyOther} -> {key}");
        });
    }

    [Test]
    public void CannotAddAnEdgeToSelf()
    {
        Assert.That(() => new Graph
            .Builder()
            .AddEdge('A', 'A', 1)
            .ToGraph(), Throws.InvalidOperationException);
    }

    [Test]
    public void CannotAddAnEdgeBetweenTheSameNodesTwice()
    {
        Assert.That(() => new Graph
            .Builder()
            .AddEdge('A', 'B', 1)
            .AddEdge('A', 'B', 1)
            .ToGraph(), Throws.InvalidOperationException);
    }

    [Test]
    public void CheapestRoute()
    {
        Assert.That(_graph.CheapestRoute('A', 'I'), Is.EqualTo(6));
    }
}
