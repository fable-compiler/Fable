from __future__ import annotations

from collections.abc import Callable, Iterator
from typing import Any

from .array_ import Array, of_seq
from .array_ import compare_to as array_compare_to
from .array_ import equals_with as array_equals_with
from .array_ import initialize as array_initialize
from .array_ import map as array_map
from .array_ import zero_create as array_zero_create
from .bases import EnumerableBase
from .exceptions import to_string
from .protocols import IEnumerable_1, IEnumerator
from .system import (
    ArgumentException__ctor_Z384F8060,
    IndexOutOfRangeException__ctor,
    NullReferenceException__ctor,
)
from .types import UNIT, Unit
from .util import Enumerator, HashByReference, array_hash, combine_hash_codes, compare, compare_primitives, equal_arrays


def _compare_items(x: object, y: object) -> int:
    if isinstance(x, float) and isinstance(y, float):
        return compare_primitives(x, y)
    return compare(x, y)


class Array2D[T](EnumerableBase[T], HashByReference):
    __slots__ = ("data", "length1", "length2")

    def __init__(self, data: Array[T], length1: int, length2: int) -> None:
        self.data = data
        self.length1 = length1
        self.length2 = length2

    def _index(self, index: tuple[int, int]) -> int:
        i, j = index
        if 0 <= i < self.length1 and 0 <= j < self.length2:
            return i * self.length2 + j
        raise IndexOutOfRangeException__ctor()

    def __getitem__(self, index: tuple[int, int]) -> T:
        return self.data[self._index(index)]

    def __setitem__(self, index: tuple[int, int], value: T) -> None:
        self.data[self._index(index)] = value

    def __len__(self) -> int:
        return len(self.data)

    def __iter__(self) -> Iterator[T]:
        return iter(self.data)

    def GetEnumerator(self, __unit: Unit = UNIT) -> IEnumerator[T]:
        return Enumerator(iter(self.data))

    def Equals(self, other: object) -> bool:
        return (
            isinstance(other, Array2D)
            and self.length1 == other.length1
            and self.length2 == other.length2
            and equal_arrays(self.data, other.data)
        )

    def CompareTo(self, other: Array2D[T]) -> int:
        return (
            compare(self.length1, other.length1)
            or compare(self.length2, other.length2)
            or array_compare_to(_compare_items, self.data, other.data)
        )

    def GetHashCode(self) -> int:
        return combine_hash_codes([self.length1, self.length2, array_hash(self.data)])

    def __eq__(self, other: object) -> bool:
        return self.Equals(other)

    def __hash__(self) -> int:
        return self.GetHashCode()

    def __str__(self) -> str:
        def item_to_string(item: object) -> str:
            return f'"{item}"' if isinstance(item, str) else to_string(item)

        rows = (
            "[" + "; ".join(item_to_string(self[i, j]) for j in range(self.length2)) + "]" for i in range(self.length1)
        )
        return "[" + "\n ".join(rows) + "]"


def equals_with[T](equals: Callable[[T, T], bool], source1: Array2D[T] | None, source2: Array2D[T] | None) -> bool:
    if source1 is None:
        return source2 is None
    if source2 is None:
        return False
    return (
        source1.length1 == source2.length1
        and source1.length2 == source2.length2
        and array_equals_with(equals, source1.data, source2.data)
    )


def compare_to[T](comparer: Callable[[T, T], int], source1: Array2D[T] | None, source2: Array2D[T] | None) -> int:
    if source1 is None:
        return 0 if source2 is None else -1
    if source2 is None:
        return 1
    return (
        compare(source1.length1, source2.length1)
        or compare(source1.length2, source2.length2)
        or array_compare_to(comparer, source1.data, source2.data)
    )


def _check_length(name: str, length: int) -> None:
    if length < 0:
        raise ArgumentException__ctor_Z384F8060(f"The input must be non-negative.\n{name} = {length}", name)


def initialize[T](length1: int, length2: int, f: Callable[[int, int], T]) -> Array2D[T]:
    _check_length("length1", length1)
    _check_length("length2", length2)
    return Array2D(array_initialize(length1 * length2, lambda n: f(*divmod(n, length2))), length1, length2)


def create[T](length1: int, length2: int, value: T) -> Array2D[T]:
    return initialize(length1, length2, lambda _i, _j: value)


def zero_create(length1: int, length2: int, zero: object) -> Array2D[Any]:
    _check_length("length1", length1)
    _check_length("length2", length2)
    return Array2D(array_zero_create(length1 * length2, zero), length1, length2)


def of_rows[T](rows: IEnumerable_1[IEnumerable_1[T]]) -> Array2D[T]:
    items = [of_seq(row) for row in of_seq(rows)]
    length2 = len(items[0]) if items else 0
    if any(len(row) != length2 for row in items):
        raise ArgumentException__ctor_Z384F8060("The arrays have different lengths.", "vals")
    return initialize(len(items), length2, lambda i, j: items[i][j])


def length[T](source: Array2D[T]) -> int:
    return len(source.data)


def length1[T](source: Array2D[T]) -> int:
    return source.length1


def length2[T](source: Array2D[T]) -> int:
    return source.length2


def rank[T](source: Array2D[T] | None) -> int:
    if source is None:
        raise NullReferenceException__ctor()
    return 2


def get_length[T](source: Array2D[T], dimension: int) -> int:
    match dimension:
        case 0:
            return source.length1
        case 1:
            return source.length2
        case _:
            raise IndexOutOfRangeException__ctor()


def get_lower_bound[T](source: Array2D[T], dimension: int) -> int:
    get_length(source, dimension)
    return 0


def get_upper_bound[T](source: Array2D[T], dimension: int) -> int:
    return get_length(source, dimension) - 1


def iterate[T](f: Callable[[T], None], source: Array2D[T]) -> None:
    for item in source.data:
        f(item)


def iterate_indexed[T](f: Callable[[int, int, T], None], source: Array2D[T]) -> None:
    for i in range(source.length1):
        for j in range(source.length2):
            f(i, j, source[i, j])


def map[T, U](f: Callable[[T], U], source: Array2D[T]) -> Array2D[U]:
    return Array2D(array_map(f, source.data), source.length1, source.length2)


def map_indexed[T, U](f: Callable[[int, int, T], U], source: Array2D[T]) -> Array2D[U]:
    return initialize(source.length1, source.length2, lambda i, j: f(i, j, source[i, j]))


def copy[T](source: Array2D[T]) -> Array2D[T]:
    return Array2D(source.data[:], source.length1, source.length2)


def _check_range(name: str, index: int, count: int, length: int) -> None:
    if index < 0 or count < 0 or index + count > length:
        raise ArgumentException__ctor_Z384F8060("The index is outside the legal range.", name)


def copy_to[T](
    source: Array2D[T],
    source_index1: int,
    source_index2: int,
    target: Array2D[T],
    target_index1: int,
    target_index2: int,
    count1: int,
    count2: int,
) -> None:
    _check_range("count1", source_index1, count1, source.length1)
    _check_range("count2", source_index2, count2, source.length2)
    _check_range("count1", target_index1, count1, target.length1)
    _check_range("count2", target_index2, count2, target.length2)
    for i in range(count1):
        for j in range(count2):
            target[target_index1 + i, target_index2 + j] = source[source_index1 + i, source_index2 + j]


def _get_range(start: int | None, finish: int | None, length: int) -> tuple[int, int]:
    first = max(start if start is not None else 0, 0)
    last = min(finish if finish is not None else length - 1, length - 1)
    return first, max(last - first + 1, 0)


def _get_target_range(start: int | None, finish: int | None, length: int) -> tuple[int, int]:
    first = start if start is not None else 0
    last = finish if finish is not None else length - 1
    return first, max(last - first + 1, 0)


def get_slice[T](
    source: Array2D[T], start1: int | None, finish1: int | None, start2: int | None, finish2: int | None
) -> Array2D[T]:
    first1, count1 = _get_range(start1, finish1, source.length1)
    first2, count2 = _get_range(start2, finish2, source.length2)
    return initialize(count1, count2, lambda i, j: source[first1 + i, first2 + j])


def get_slice_fixed1[T](source: Array2D[T], index1: int, start2: int | None, finish2: int | None) -> Array[T]:
    first, count = _get_range(start2, finish2, source.length2)
    return array_initialize(count, lambda j: source[index1, first + j])


def get_slice_fixed2[T](source: Array2D[T], start1: int | None, finish1: int | None, index2: int) -> Array[T]:
    first, count = _get_range(start1, finish1, source.length1)
    return array_initialize(count, lambda i: source[first + i, index2])


def set_slice[T](
    target: Array2D[T],
    start1: int | None,
    finish1: int | None,
    start2: int | None,
    finish2: int | None,
    source: Array2D[T],
) -> None:
    first1, count1 = _get_target_range(start1, finish1, target.length1)
    first2, count2 = _get_target_range(start2, finish2, target.length2)
    for i in range(count1):
        for j in range(count2):
            target[first1 + i, first2 + j] = source[i, j]


def set_slice_fixed1[T](
    target: Array2D[T], index1: int, start2: int | None, finish2: int | None, source: Array[T]
) -> None:
    first, count = _get_range(start2, finish2, target.length2)
    for j in range(count):
        target[index1, first + j] = source[j]


def set_slice_fixed2[T](
    target: Array2D[T], start1: int | None, finish1: int | None, index2: int, source: Array[T]
) -> None:
    first, count = _get_range(start1, finish1, target.length1)
    for i in range(count):
        target[first + i, index2] = source[i]
