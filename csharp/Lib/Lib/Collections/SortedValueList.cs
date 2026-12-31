namespace Lib.Collections;

/// <summary>
/// Items in this list are sorted. If instances of this list contain the same items, those instances
/// are guaranteed to be the same reference.
/// </summary>
public abstract class SortedValueList<T>
{
    private class EmptyList : SortedValueList<T>
    {
        public override int Count => 0;
    }

    public static SortedValueList<T> Empty { get; } = new EmptyList();

    public abstract int Count { get; }
}
