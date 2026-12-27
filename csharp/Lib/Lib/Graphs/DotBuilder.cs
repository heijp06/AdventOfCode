using Lib.TextWriters;

namespace Lib.Graphs;

public class DotBuilder
{
    private readonly string _graphName;
    private Dictionary<object, string> _nodeNames = [];
    private Dictionary<string, string> _nodeLabels = [];
    private int _nodeNumber = 1;
    private List<(object, object)> _edges = [];
    public DotBuilder(string graphName)
    {
        _graphName = graphName;
    }
    public DotBuilder AddNode(object node, string? label = null)
    {
        if (!_nodeNames.TryGetValue(node, out var name))
        {
            name = "node" + _nodeNumber++;
            _nodeNames[node] = name;
        }
        _nodeLabels[name] = label ?? node.ToString() ?? name;
        return this;
    }
    public DotBuilder AddEdge(object node1, object node2)
    {
        _edges.Add((node1, node2));
        return this;
    }
    public void Build(TextWriter writer)
    {
        var indentedWriter = new IndentedWriter(writer);
        indentedWriter.WriteLine($"digraph \"{_graphName}\" {{");
        indentedWriter.Indent();
        foreach (var (name, label) in _nodeLabels)
            indentedWriter.WriteLine($"{name} [label=\"{label}\"]");
        foreach (var (node1, node2) in _edges.Distinct())
            indentedWriter.WriteLine($"{_nodeNames[node1]} -> {_nodeNames[node2]}");
        indentedWriter.Dedent();
        indentedWriter.Write("}");
    }
}
