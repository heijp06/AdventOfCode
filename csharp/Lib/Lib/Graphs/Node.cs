using System.Collections.Immutable;
using System.Numerics;
using System.Runtime.CompilerServices;

namespace Lib.Graphs;

public sealed record Node<TKey, TEdgeWeight>(TKey Key)
    where TKey : notnull
    where TEdgeWeight : INumber<TEdgeWeight>
{
    public ImmutableDictionary<TKey, Edge<TKey, TEdgeWeight>> Edges { get; private init; } = [];

    public Node<TKey, TEdgeWeight> AddEdge(Node<TKey, TEdgeWeight> other, TEdgeWeight edgeWeight) => new(Key)
    {
        Edges = Edges.SetItem(other.Key, new Edge<TKey, TEdgeWeight>(other, edgeWeight))
    };

    public bool Equals(Node<TKey, TEdgeWeight>? other) => ReferenceEquals(this, other);

    public override int GetHashCode() => RuntimeHelpers.GetHashCode(this);
}