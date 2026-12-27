using Lib.Graphs;
using Lib.TextWriters;
using System.Numerics;

namespace Lib.Extensions;

public static class GraphExtensions
{
    public static void Dot<TNodeKey, TEdgeWeight>
        (this Graph<TNodeKey, TEdgeWeight> graph)
        where TNodeKey : notnull, IComparable<TNodeKey>
        where TEdgeWeight : INumber<TEdgeWeight>
    {
        var seen = new HashSet<(TNodeKey, TNodeKey)>();
        var dump = new ConsoleAndDebugWriter();

        dump.WriteLine("graph abc");
        dump.WriteLine("{");

        foreach (var node in graph.Nodes)
        {
            foreach (var edge in node.Edges)
            {
                var key1 = node.Key;
                var key2 = edge.Value.Node.Key;
                var tuple = key1.CompareTo(key2) < 1 ? (key1, key2) : (key2, key1);
                if (seen.Add(tuple))
                    dump.WriteLine($"  \"{key1}\" -- \"{key2}\" [label=\"{edge.Value.Weight}\"]");
            }
        }

        dump.WriteLine("}");
    }
}
