using System.Numerics;

namespace Lib;

public class Calc
{
    public static TNumber GreatestCommonDivisor<TNumber>(TNumber a, TNumber b)
        where TNumber : IBinaryInteger<TNumber>
    {
        while (b != TNumber.Zero)
            (a, b) = (b, TNumber.DivRem(a, b).Remainder);
        return a;
    }

    public static TNumber GreatestCommonDivisor<TNumber>(IEnumerable<TNumber> numbers)
        where TNumber : IBinaryInteger<TNumber> =>
        numbers.Aggregate((acc, number) => GreatestCommonDivisor(acc, number));

    public static TNumber GreatestCommonDivisor<TNumber>(params TNumber[] numbers)
        where TNumber : IBinaryInteger<TNumber> => GreatestCommonDivisor(numbers);

    public static TNumber LeastCommonMultiple<TNumber>(TNumber a, TNumber b)
        where TNumber : IBinaryInteger<TNumber>
        => a * b / GreatestCommonDivisor(a, b);

    public static TNumber Faculty<TNumber>(TNumber a)
        where TNumber : IBinaryInteger<TNumber>
    {
        if (a <= TNumber.One)
            return TNumber.One;
        var result = a;
        while (a-- > TNumber.One)
            result *= a;
        return result;
    }
}
