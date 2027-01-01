using System.Collections;

namespace Lib.Collections;

/// <summary>
/// Items in this list are sorted. If instances of this list contain the same items, those instances
/// are guaranteed to be the same reference.
/// </summary>
public abstract class SortedValueSet<T> : IEnumerable<T>
    where T : notnull, IComparable<T>
{
    private class EmptySet : SortedValueSet<T>
    {
        private EmptySet()
        {
        }
        public static SortedValueSet<T> Instance { get; } = new EmptySet();
        public override int Count => 0;
        public override SortedValueSet<T> Add(T value) => SetNode.Create(Empty, value, Empty);
        public override SortedValueSet<T> Remove(T value) => Empty;
        public override IEnumerator<T> GetEnumerator()
        {
            yield break;
        }
        public override int GetHashCode() => 0;
        public override T First() => throw new InvalidOperationException();
        public override T Last() => throw new InvalidOperationException();
        public override string ToString() => "{}";
    }
    private class SetNode : SortedValueSet<T>
    {
        private static readonly
            Dictionary<(SortedValueSet<T>, T, SortedValueSet<T>), SortedValueSet<T>> Instances = [];
        private static readonly Dictionary<int, List<SortedValueSet<T>>> InstancesByHashCode = [];
        public static SortedValueSet<T> Create(SortedValueSet<T> left, T value, SortedValueSet<T> right)
        {
            if (Instances.TryGetValue((left, value, right), out var instance))
                return instance;
            instance = new SetNode(left, value, right);
            if (InstancesByHashCode.TryGetValue(instance.GetHashCode(), out var list))
            {
                var other = list
                    .FirstOrDefault(other => other.Count == instance.Count && other.SequenceEqual(instance));
                if (other != null)
                    return other;
            }
            list ??= new List<SortedValueSet<T>>();
            list.Add(instance);
            Instances[(left, value, right)] = instance;
            InstancesByHashCode[instance.GetHashCode()] = list;
            return instance;
        }
        private SetNode(SortedValueSet<T> left, T value, SortedValueSet<T> right)
        {
            _left = left;
            _value = value;
            _right = right;
            Count = left.Count + 1 + right.Count;
            _hashCode = left.GetHashCode() ^ value.GetHashCode() ^ right.GetHashCode();
        }

        private readonly SortedValueSet<T> _left;
        private readonly T _value;
        private readonly SortedValueSet<T> _right;
        private readonly int _hashCode;
        public override int Count { get; }
        public override SortedValueSet<T> Add(T value)
        {
            if (value.CompareTo(_value) < 0)
            {
                var left = _left.Add(value);
                return left != _left ? Create(left, _value, _right) : this;
            }
            if (value.CompareTo(_value) > 0)
            {
                var right = _right.Add(value);
                return right != _right ? Create(_left, _value, right) : this;
            }
            return this;
        }
        public override SortedValueSet<T> Remove(T value)
        {
            if (value.CompareTo(_value) < 0)
            {
                var left = _left.Remove(value);
                return left != _left ? Create(left, _value, _right) : this;
            }
            if (value.CompareTo(_value) > 0)
            {
                var right = _right.Remove(value);
                return right != _right ? Create(_left, _value, right) : this;
            }
            if (_left == Empty)
                return _right;
            if (_right == Empty)
                return _left;
            if (Random.Next(2) == 0)
            {
                var leftLast = _left.Last();
                return Create(_left.Remove(leftLast), leftLast, _right);
            }
            else
            {
                var rightFirst = _right.First();
                return Create(_left, rightFirst, _right.Remove(rightFirst));
            }
        }
        public override int GetHashCode() => _hashCode;
        public override IEnumerator<T> GetEnumerator()
        {
            foreach (var item in _left)
                yield return item;
            yield return _value;
            foreach (var item in _right)
                yield return item;
        }
        public override T First() => _left == Empty ? _value : _left.First();
        public override T Last() => _right == Empty ? _value : _right.Last();
        public override string ToString() => "{" + string.Join(", ", this) + "}";
    }
    private static readonly Random Random = new(433024253);
    public static SortedValueSet<T> Empty { get; } = EmptySet.Instance;
    public abstract int Count { get; }
    public abstract SortedValueSet<T> Add(T value);
    public abstract SortedValueSet<T> Remove(T value);
    public abstract override int GetHashCode();
    public abstract IEnumerator<T> GetEnumerator();
    public abstract T First();
    public abstract T Last();
    public abstract override string ToString();
    IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();
}
