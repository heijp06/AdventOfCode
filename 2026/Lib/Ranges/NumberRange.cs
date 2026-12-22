using System.Runtime.CompilerServices;

namespace Lib.Ranges;

/// <summary>
/// Represents a range of numbers.
/// </summary>
public abstract class NumberRange
{
    private class EmptyRange : NumberRange
    {
        public override long Start => throw new InvalidOperationException();
        public override long End => throw new InvalidOperationException();
        public override long Length => 0;
        public override bool Equals(object? obj) => ReferenceEquals(Empty, obj);
        public override int GetHashCode() => RuntimeHelpers.GetHashCode(Empty);
        public override NumberRange Negate() => Empty;
        public override NumberRange ApplyOffset(long offset) => Empty;
        public override (NumberRange, NumberRange) SplitBefore(long where) => (Empty, Empty);
        public override string ToString() => "[]";
    }

    private class NumberRangeImp : NumberRange
    {
        public NumberRangeImp(long start, long end)
        {
            if (start > end) throw new ArgumentException($"Start of range ({start}) must not exceed end ({end}).");
            Start = start;
            End = end;
        }

        public override long Start { get; }
        public override long End { get; }
        public override long Length => End - Start + 1;
        public override NumberRange ApplyOffset(long offset) => new NumberRangeImp(Start + offset, End + offset);
        public override NumberRange Negate() => new NumberRangeImp(-End, -Start);
        public override (NumberRange, NumberRange) SplitBefore(long where)
        {
            if (where <= Start) return (Empty, this);
            return where > End
                ? (this, Empty)
                : ((Start, where - 1), (where, End));
        }

        public override bool Equals(object? obj)
        {
            if (obj is not NumberRangeImp other) return false;
            if (ReferenceEquals(this, other)) return true;
            return Start == other.Start && End == other.End;
        }
        public override int GetHashCode() => HashCode.Combine(Start, End);
        public override string ToString() => Start == End ? $"[{Start}]" : $"[{Start} {End}]";
    }

    public static NumberRange Empty = new EmptyRange();

    public abstract long Start { get; }
    public abstract long End { get; }
    public abstract NumberRange ApplyOffset(long offset);
    public abstract NumberRange Negate();
    public abstract (NumberRange, NumberRange) SplitBefore(long where);
    public (NumberRange, NumberRange) SplitAfter(long where) => SplitBefore(where + 1);
    public abstract long Length { get; }
    public abstract override bool Equals(object? obj);
    public abstract override int GetHashCode();
    public abstract override string ToString();

    public static NumberRange FromNumber(long number) => new NumberRangeImp(number, number);
    public static NumberRange FromPair(long start, long end) => new NumberRangeImp(start, end);
    public static NumberRange FromPair((long Start, long End) pair) => new NumberRangeImp(pair.Start, pair.End);

    public static implicit operator NumberRange((long Start, long End) pair) => FromPair(pair);
    public static implicit operator NumberRange(long number) => FromNumber(number);
    public static bool operator ==(NumberRange left, NumberRange right) =>
        ReferenceEquals(left, right) || left.Equals(right);
    public static bool operator !=(NumberRange left, NumberRange right) => !(left == right);
}