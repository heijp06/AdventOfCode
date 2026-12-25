using System.Numerics;

namespace Lib.Equations;

/// <summary>
/// Represents a linear system of equations.
/// </summary>
/// <typeparam name="TVariableName">The type of the variable names.</typeparam>
/// <typeparam name="TVariableValue">
/// The type of the variable values. This should support add, subtract, multiply and divide.
/// </typeparam>
/// <typeparam name="TCoefficient">
/// The type of the coefficients in the equation. This should be an integral number type.
/// </typeparam>
/// <remarks>
/// This type represents a sparse matrix, where the columns are the variables and the rows the equations.
/// </remarks>
public class LinearSystem<TCoefficient, TVariableName, TVariableValue>
    where TVariableName : notnull
    where TVariableValue : IAdditionOperators<TVariableValue, TVariableValue, TVariableValue>,
                   ISubtractionOperators<TVariableValue, TVariableValue, TVariableValue>,
                   IMultiplyOperators<TVariableValue, TCoefficient, TVariableValue>,
                   IDivisionOperators<TVariableValue, TCoefficient, TVariableValue>
    where TCoefficient : IBinaryInteger<TCoefficient>
{
    private readonly Dictionary<TVariableName, Variable> _variables = [];
    private readonly List<Equation> _equations = [];
    public void AddEquation(IEnumerable<(TCoefficient Coefficient, TVariableName Variable)> terms, TVariableValue value)
    {
        var equation = new Equation(value);
        _equations.Add(equation);
        foreach (var (coefficient, name) in terms)
        {
            if (!_variables.TryGetValue(name, out var variable))
            {
                variable = new(name);
                _variables[name] = variable;
            }
            var term = new Term(coefficient, variable, equation);
            variable.Terms.Add(term);
            equation.Terms.Add(term);
        }
    }

    private class Term(TCoefficient coefficient, Variable variable, Equation equation)
    {
        public TCoefficient Coefficient { get; } = coefficient;
        public Variable Variable { get; } = variable;
        public Equation Equation { get; } = equation;
    }

    private class Equation(TVariableValue value)
    {
        public TVariableValue Value { get; } = value;
        public List<Term> Terms { get; } = [];
    }

    private class Variable(TVariableName name)
    {
        public TVariableName Name { get; } = name;
        public List<Term> Terms { get; } = [];
    }
}
