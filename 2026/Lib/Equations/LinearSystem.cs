using System.Numerics;

namespace Lib.Equations;

/// <summary>
/// Represents a linear system of equations.
/// </summary>
/// <typeparam name="TVariableName">The type of the variable names.</typeparam>
/// <typeparam name="TVariableValue">
/// The type of the variable values, this should support add, subtract, multiply and divide.
/// </typeparam>
/// <typeparam name="TCoefficient">
/// The type of the coefficients in the equation, this should be an integral number type.
/// </typeparam>
public class LinearSystem<TVariableName, TVariableValue, TCoefficient>
    where TVariableValue : IAdditionOperators<TVariableValue, TVariableValue, TVariableValue>,
                   ISubtractionOperators<TVariableValue, TVariableValue, TVariableValue>,
                   IMultiplyOperators<TVariableValue, TCoefficient, TVariableValue>,
                   IDivisionOperators<TVariableValue, TCoefficient, TVariableValue>
    where TCoefficient : IBinaryInteger<TCoefficient>
{
    public void AddEquation(IEnumerable<(TVariableName Variable, long Coefficient)> terms, TVariableValue value)
    {
        // Add a column header for each variable that does not have a column yet.
        //  A column header contains the name of the variable.
        //  A column header contains a pointer to the term node of the first equation the variable occurs in.
        // Add a row for this equation.
        //  A row header contains the value of the equation.
        //  A row header contains a row pointer to the first term node of the equation.
        // For each term in the equation add a term node to the matrix.
        // A term node contains the coefficient of the term.
        //  It does not contain the variable name, because that is already in the column.
        throw new NotImplementedException();
    }
}
