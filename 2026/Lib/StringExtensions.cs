namespace Lib;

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
                if (c == '-')
                    isNegative = allowNegative;
                if (char.IsDigit(c))
                {
                    number = number * 10 + c - '0';
                    inNumber = true;
                }
                else if (inNumber)
                {
                    yield return isNegative ? -number : number;
                    inNumber = false;
                    isNegative = c == '-';
                    number = 0;
                }
            }
            if (inNumber)
            {
                yield return isNegative ? -number : number;
            }
        }
    }
}
