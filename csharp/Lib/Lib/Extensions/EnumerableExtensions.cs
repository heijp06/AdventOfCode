using System.Collections.Immutable;

namespace Lib.Extensions;

public static class EnumerableExtensions
{
    extension<TSource>(IEnumerable<TSource> sequence)
    {
        public (TResult1, TResult2) Max<TResult1, TResult2>(
            Func<TSource, TResult1> selector1, Func<TSource, TResult2> selector2)
            where TResult1 : IComparable<TResult1>
            where TResult2 : IComparable<TResult2>
        {
            var result1 = default(TResult1);
            var result2 = default(TResult2);
            var first = true;
            foreach (var item in sequence)
            {
                var value1 = selector1(item);
                if (first || (value1 != null && value1.CompareTo(result1) > 0))
                    result1 = value1;

                var value2 = selector2(item);
                if (first || (value2 != null && value2.CompareTo(result2) > 0))
                    result2 = value2;

                first = false;
            }

            if (first)
                throw new InvalidOperationException();

            return (result1!, result2!);
        }

        public IEnumerable<IEnumerable<TSource>> Combinations(int n)
        {
            ArgumentOutOfRangeException.ThrowIfNegative(n);
            return sequence.Combinations(0, n);
        }

        private IEnumerable<IEnumerable<TSource>> Combinations(int start, int n)
        {
            if (n == 0)
            {
                yield return [];
                yield break;
            }

            ImmutableArray<TSource> items = [.. sequence];
            for (var i = start; i <= items.Length - n; i++)
                foreach (var tail in items.Combinations(i + 1, n - 1))
                    yield return [items[i], .. tail];
        }

        public IEnumerable<IEnumerable<TSource>> Permutations()
        {
            ImmutableArray<TSource> items = [.. sequence];
            if (items.Length == 0)
            {
                yield return [];
                yield break;
            }

            for (var i = 0; i < items.Length; i++)
            {
                ImmutableArray<TSource> newItems = [.. items[..i], .. items[(i + 1)..]];
                foreach (var permutation in newItems.Permutations())
                    yield return [items[i], .. permutation];
            }
        }
    }
}
