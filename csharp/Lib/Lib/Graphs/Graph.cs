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
            if (nodeKey1.Equals(nodeKey2))
                throw new InvalidOperationException(
                    $"Cannot add an edge between node '{nodeKey1}' and node '{nodeKey1}'.");

            if (!_nodes.TryGetValue(nodeKey1, out var node1))
                node1 = new Node<TNodeKey, TEdgeWeight>(nodeKey1);
            if (!_nodes.TryGetValue(nodeKey2, out var node2))
                node2 = new Node<TNodeKey, TEdgeWeight>(nodeKey2);

            if (node1.Edges.ContainsKey(nodeKey2) || node2.Edges.ContainsKey(nodeKey1))
                throw new InvalidOperationException(
                    $"There is already an edge between node '{nodeKey1}' and node '{nodeKey2}'.");

            _nodes[nodeKey1] = node1.AddEdge(node2, weight);
            _nodes[nodeKey2] = node2.AddEdge(node1, weight);
            return this;
        }

        public Builder AddEdge(TNodeKey nodeKey1, TNodeKey nodeKey2) => AddEdge(nodeKey1, nodeKey2, TEdgeWeight.One);

        public Graph<TNodeKey, TEdgeWeight> ToGraph()
        {
            return new Graph<TNodeKey, TEdgeWeight>(_nodes.ToImmutableDictionary());
        }
    }

    public bool TryGetShortestRoute(TNodeKey nodeKey1, TNodeKey nodeKey2, out TEdgeWeight length)
    {
        var costs = new Dictionary<TNodeKey, TEdgeWeight> { [nodeKey1] = TEdgeWeight.Zero };
        HashSet<TNodeKey> current = [nodeKey1];
        HashSet<TNodeKey> next = [];

        while (current.Count > 0)
        {
            foreach (var key in current)
            {
                var node = _nodes[key];
                var cost = costs[key];
                foreach (var edge in node.Edges)
                {
                    var newCost = cost + edge.Value.Weight;
                    if (!costs.TryGetValue(edge.Key, out var otherCost) || newCost < otherCost)
                    {
                        if (!edge.Key.Equals(nodeKey2))
                            next.Add(edge.Key);
                        costs[edge.Key] = newCost;
                    }
                }
            }

            (current, next) = (next, current);
            next.Clear();
        }


        if (costs.TryGetValue(nodeKey2, out var result))
        {
            length = result;
            return true;
        }
        else
        {
            length = TEdgeWeight.Zero;
            return false;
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
    }
}
