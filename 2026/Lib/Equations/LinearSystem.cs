using System.Numerics;

namespace Lib.Equations;

public class LinearSystem<TVariable, TValue>
    where TValue : IAdditionOperators<TValue, TValue, TValue>,
                   ISubtractionOperators<TValue, TValue, TValue>,
                   IMultiplyOperators<TValue, long, TValue>,
                   IDivisionOperators<TValue, long, TValue>
{
    public void AddEquation(IEnumerable<(TVariable Variable, long Coefficient)> terms, TValue value)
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
