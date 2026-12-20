using System.Collections.Immutable;

namespace Lib.Ranges;

/// <summary>
/// Represents a range of numbers.
/// </summary>
public class NumberRange
{
    /// <summary>
    /// Initializes a new instance of the <see cref="NumberRange"/> class.
    /// </summary>
    /// <param name="start">The inclusive start of the range.</param>
    /// <param name="end">The inclusive end of the range.</param>
    private NumberRange(long start, long end)
    {
        if (start > end) throw new ArgumentException($"Start of range ({start}) must not exceed end ({end}).");
        Start = start;
        End = end;
    }

    public long Start { get; }
    public long End { get; }

    public static NumberRange FromNumber(long number) => new(number, number);
    public static NumberRange FromPair(long start, long end) => new(start, end);
    public static NumberRange FromPair((long Start, long End) pair) => new(pair.Start, pair.End);
    public NumberRange Offset(long offset) => new(Start + offset, End + offset);
    public NumberRange Negate() => new(-End, -Start);
    public ImmutableList<NumberRange> SplitBefore(long where) =>
        where <= Start || where > End ? [this] : [(Start, where - 1), (where, End)];
    public ImmutableList<NumberRange> SplitAfter(long where) => SplitBefore(where + 1);

    public override bool Equals(object? obj)
    {
        if (obj is not NumberRange other) return false;
        if (ReferenceEquals(this, other)) return true;
        return Start == other.Start && End == other.End;
    }
    public override int GetHashCode() => HashCode.Combine(Start, End);
    public override string ToString() => Start == End ? $"[{Start}]" : $"[{Start} {End}]";

    public static implicit operator NumberRange((long Start, long End) pair) => FromPair(pair);
    public static implicit operator NumberRange(long number) => FromNumber(number);
    public static bool operator ==(NumberRange left, NumberRange right) =>
        ReferenceEquals(left, right) || left.Equals(right);
    public static bool operator !=(NumberRange left, NumberRange right) => !(left == right);
}