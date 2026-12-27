using System.Numerics;

namespace Lib.Graphs;

public record Edge<TNodeKey, TEdgeWeight>(
    Node<TNodeKey, TEdgeWeight> Node, TEdgeWeight Weight)
    where TNodeKey : notnull
    where TEdgeWeight : INumber<TEdgeWeight>
{
}