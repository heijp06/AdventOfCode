using System.Collections.Immutable;
using System.Numerics;

namespace Lib.Graphs;

public class Graph<TNodeKey, TEdgeWeight>
    where TNodeKey : notnull
    where TEdgeWeight : INumber<TEdgeWeight>
{
    private Graph(ImmutableDictionary<TNodeKey, Node<TNodeKey, TEdgeWeight>> nodes)
    {
        _nodes = nodes;
        Nodes = [.. nodes.Values];
    }

    private ImmutableDictionary<TNodeKey, Node<TNodeKey, TEdgeWeight>> _nodes;

    public ImmutableList<Node<TNodeKey, TEdgeWeight>> Nodes { get; }

    public Node<TNodeKey, TEdgeWeight> this[TNodeKey key] => _nodes[key];

    public class Builder
    {
        private Dictionary<TNodeKey, Node<TNodeKey, TEdgeWeight>> _nodes = new();

        public Builder AddEdge(TNodeKey nodeKey1, TNodeKey nodeKey2, TEdgeWeight weight)
        {
            if (!_nodes.TryGetValue(nodeKey1, out var node1))
                node1 = new Node<TNodeKey, TEdgeWeight>(nodeKey1);
            if (!_nodes.TryGetValue(nodeKey2, out var node2))
                node2 = new Node<TNodeKey, TEdgeWeight>(nodeKey2);
            _nodes[nodeKey1] = node1.AddEdge(node2, weight);
            _nodes[nodeKey2] = node2.AddEdge(node1, weight);
            return this;
        }

        public Graph<TNodeKey, TEdgeWeight> ToGraph()
        {
            return new Graph<TNodeKey, TEdgeWeight>(_nodes.ToImmutableDictionary());
        }
    }
}

public class Graph
{
    private Graph()
    {
    }

    public class Builder
    {
        public Graph<TNodeKey, TEdgeWeight>.Builder AddEdge<TNodeKey, TEdgeWeight>(
            TNodeKey node1, TNodeKey node2, TEdgeWeight weight)
            where TNodeKey : notnull
            where TEdgeWeight : INumber<TEdgeWeight>
        {
            return new Graph<TNodeKey, TEdgeWeight>
                .Builder()
                .AddEdge(node1, node2, weight);
        }

        public Graph<TNodeKey, int>.Builder AddEdge<TNodeKey>(TNodeKey node1, TNodeKey node2)
            where TNodeKey : notnull
        {
            return new Graph<TNodeKey, int>
                .Builder()
                .AddEdge(node1, node2, 1);
        }
    }
}
