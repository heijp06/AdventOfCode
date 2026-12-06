namespace Lib;

public static class StringExtensions
{
    public static IEnumerable<int> Ints(this string s)
    {
        var number = 0;
        var inNumber = false;
        foreach (char c in s)
        {
            if (char.IsDigit(c))
            {
                number = number * 10 + c - '0';
                inNumber = true;
            }
            else if (inNumber)
            {
                yield return number;
                inNumber = false;
                number = 0;
            }
        }
        if (inNumber)
        {
            yield return number;
        }
    }
}
