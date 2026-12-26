using System.Collections.Immutable;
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
    private readonly ImmutableList<(ImmutableList<(TCoefficient Coefficient, TVariableName Variable)> Terms, TVariableValue Value)>
        _equations = [];

    private LinearSystem(ImmutableList<(ImmutableList<(TCoefficient Coefficient, TVariableName Variable)> Terms, TVariableValue Value)>
        equations)
    {
        _equations = equations;
    }

    public TVariableValue this[TVariableName name] => _equations
        .Single(equation => equation.Terms.Count == 1 && equation.Terms[0].Variable.Equals(name))
        .Value;

    public LinearSystem<TCoefficient, TVariableName, TVariableValue> GaussianElimination()
    {
        var matrix = new SparseMatrix();
        foreach (var equation in _equations)
            matrix.AddEquation(equation.Terms, equation.Value);

        matrix.GaussianElimination();

        var builder = new Builder();
        foreach (var (terms, value) in matrix.GetEquations())
            builder.AddEquation(terms, value);
        return builder.Build();
    }

    private class SparseMatrix
    {
        private readonly Dictionary<TVariableName, Variable> _variables = [];
        private readonly List<Equation> _equations = [];
        public void AddEquation(IEnumerable<(TCoefficient Coefficient, TVariableName Variable)> terms, TVariableValue value)
        {
            var equation = new Equation(value);
            foreach (var (coefficient, name) in terms)
            {
                if (coefficient == TCoefficient.Zero)
                    continue;
                if (!_variables.TryGetValue(name, out var variable))
                {
                    variable = new(name);
                    _variables[name] = variable;
                }
                var term = new Term(coefficient, variable, equation);
                variable.Terms.Add(term);
                equation.Terms.Add(term);
            }
            if (equation.Terms.Count > 0)
                _equations.Add(equation);
        }

        public IEnumerable<(IEnumerable<(TCoefficient Coefficient, TVariableName Variable)> Terms, TVariableValue Value)>
            GetEquations() => _equations
                .Select(equation => (equation.Terms.Select(t => (t.Coefficient, t.Variable.Name)), equation.Value));

        internal void GaussianElimination()
        {
            HashSet<Equation> seen = [];
            foreach (var variable in _variables.Values)
            {
                var term = variable
                    .Terms
                    .Where(term => !seen.Contains(term.Equation))
                    .MinBy(term => TCoefficient.Abs(term.Coefficient));
                if (term == null)
                    continue;
                var equation = term.Equation;
                seen.Add(equation);
                var coefficient = term.Coefficient;
                ImmutableList<Term> otherTerms = [.. variable.Terms.Where(t => !seen.Contains(t.Equation) && t != term)];
                foreach (var otherTerm in otherTerms)
                {
                    var otherCoefficient = otherTerm.Coefficient;
                    var otherEquation = otherTerm.Equation;
                    otherEquation.Multiply(coefficient);
                    equation.Multiply(otherCoefficient);
                    otherEquation.Subtract(equation);
                    equation.Divide(otherCoefficient);
                    otherEquation.Normalize();
                }
            }
        }

        private class Term(TCoefficient coefficient, Variable variable, Equation equation)
        {
            public TCoefficient Coefficient { get; set; } = coefficient;
            public Variable Variable { get; } = variable;
            public Equation Equation { get; } = equation;
            public override string ToString() => $"{Coefficient}*{Variable.Name}";
        }

        private class Equation(TVariableValue value)
        {
            public TVariableValue Value { get; set; } = value;
            public List<Term> Terms { get; } = [];

            public void Multiply(TCoefficient number)
            {
                Value *= number;
                Terms.ForEach(term => term.Coefficient *= number);
            }

            public void Divide(TCoefficient number)
            {
                Value /= number;
                Terms.ForEach(term => term.Coefficient /= number);
            }

            public void Subtract(Equation equation)
            {
                foreach (Term theirTerm in equation.Terms)
                {
                    var myTerm = theirTerm.Variable.Terms.Find(t => t.Equation == this);
                    if (myTerm == null)
                    {
                        myTerm = new Term(-theirTerm.Coefficient, theirTerm.Variable, this);
                        theirTerm.Variable.Terms.Add(myTerm);
                        Terms.Add(myTerm);
                    }
                    else
                        myTerm.Coefficient -= theirTerm.Coefficient;
                }
                Value -= equation.Value;
            }

            public void Normalize()
            {
                for (int i = Terms.Count - 1; i >= 0; i--)
                {
                    if (Terms[i].Coefficient != TCoefficient.Zero)
                        continue;
                    Terms[i].Variable.Terms.Remove(Terms[i]);
                    Terms.RemoveAt(i);
                }
                if (Terms.Count == 0)
                    return;
                var gcd = Calc.GreatestCommonDivisor(Terms.Select(term => term.Coefficient));
                Divide(gcd);
            }

            public override string ToString() => $"{string.Join(" + ", Terms)} = {Value}";
        }

        private class Variable(TVariableName name)
        {
            public TVariableName Name { get; } = name;
            public List<Term> Terms { get; } = [];
            public override string ToString() => string.Join(", ", Terms);
        }
    }

    public class Builder
    {
        private static readonly
            List<(ImmutableList<(TCoefficient Coefficient, TVariableName Variable)>, TVariableValue Value)>
            _equations = [];

        public Builder AddEquation(IEnumerable<(TCoefficient Coefficient, TVariableName Variable)> terms, TVariableValue value)
        {
            _equations.Add(([.. terms], value));
            return this;
        }

        public LinearSystem<TCoefficient, TVariableName, TVariableValue> Build()
        {
            return new LinearSystem<TCoefficient, TVariableName, TVariableValue>([.. _equations]);
        }
    }
}

public class LinearSystem
{
    private LinearSystem()
    {
    }

    public class Builder
    {
        public LinearSystem<TCoefficient, TVariableName, TVariableValue>.Builder AddEquation<TCoefficient, TVariableName, TVariableValue>(IEnumerable<(TCoefficient Coefficient, TVariableName Variable)> terms, TVariableValue value)
            where TVariableName : notnull
            where TVariableValue : IAdditionOperators<TVariableValue, TVariableValue, TVariableValue>,
                           ISubtractionOperators<TVariableValue, TVariableValue, TVariableValue>,
                           IMultiplyOperators<TVariableValue, TCoefficient, TVariableValue>,
                           IDivisionOperators<TVariableValue, TCoefficient, TVariableValue>
            where TCoefficient : IBinaryInteger<TCoefficient>
        {
            var builder = new LinearSystem<TCoefficient, TVariableName, TVariableValue>.Builder()
                .AddEquation([.. terms], value);
            return builder;
        }
    }
}
