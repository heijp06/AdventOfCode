namespace Lib.Extensions;

public static class StringExtensions
{
    extension(string s)
    {
        public IEnumerable<int> Ints(bool allowNegative = false) =>
            s.Longs(allowNegative).Select(number => (int)number);

        public IEnumerable<long> Longs(bool allowNegative = false)
        {
            var number = 0L;
            var inNumber = false;
            var isNegative = false;
            foreach (char c in s)
            {
                if (char.IsDigit(c))
                {
                    number = number * 10 + c - '0';
                    inNumber = true;
                    continue;
                }
                if (inNumber)
                {
                    yield return isNegative ? -number : number;
                    inNumber = false;
                    number = 0;
                }
                isNegative = allowNegative && c == '-';
            }
            if (inNumber)
            {
                yield return isNegative ? -number : number;
            }
        }
    }
}
