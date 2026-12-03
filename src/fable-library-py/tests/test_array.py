import random
from typing import Any, Literal, TypeVar, cast

import hypothesis.strategies as st
import pytest
from fable_library.core import (
    array,
    byte,
    float32,
    float64,
    int16,
    int32,
    int64,
    sbyte,
    uint16,
    uint32,
    uint64,
)
from hypothesis import given
from hypothesis.strategies import DrawFn
from pydantic import BaseModel


_T = TypeVar("_T")

# Use direct reference instead of type alias to ensure __class_getitem__ is called
Array = array.FSharpArray

T = TypeVar("T")

# Define valid array types
ValidArrayType = Literal[
    "Int8", "UInt8", "Int16", "UInt16", "Int32", "UInt32", "Int64", "UInt64", "Float32", "Float64", "String", "Generic"
]

anything = st.one_of(
    st.integers(),
    st.text(),
    st.booleans(),
    st.floats(allow_nan=False, allow_infinity=False),
    st.binary(),
    st.dictionaries(st.text(), st.integers()),
    st.none(),
)

array_types = {
    "Int8": st.integers(min_value=-128, max_value=127).map(lambda x: sbyte(x)),
    "UInt8": st.integers(min_value=0, max_value=255).map(lambda x: byte(x)),
    "Int16": st.integers(min_value=-32768, max_value=32767).map(lambda x: int16(x)),
    "UInt16": st.integers(min_value=0, max_value=65535).map(lambda x: uint16(x)),
    "Int32": st.integers(min_value=-2147483648, max_value=2147483647).map(lambda x: int32(x)),
    "UInt32": st.integers(min_value=0, max_value=4294967295).map(lambda x: uint32(x)),
    "Int64": st.integers(min_value=-9223372036854775808, max_value=9223372036854775807).map(lambda x: int64(x)),
    "UInt64": st.integers(min_value=0, max_value=18446744073709551615).map(lambda x: uint64(x)),
    "Float32": st.floats(allow_nan=False, allow_infinity=False).map(lambda x: float32(x)),
    "Float64": st.floats(allow_nan=False, allow_infinity=False).map(lambda x: float64(x)),
    "String": st.text(),
    "Generic": anything,
}


# Create a composite strategy that generates both array_type and matching elements
@st.composite
def array_with_elements(draw: DrawFn, min_size: int = 0) -> tuple[ValidArrayType, list[Any]]:
    # Draw the array type
    array_type = draw(st.sampled_from(list(array_types.keys())))
    # Draw elements of appropriate type
    elements = draw(st.lists(array_types[array_type], min_size=min_size))
    return cast(ValidArrayType, array_type), elements


@st.composite
def array_with_valid_index(draw: DrawFn) -> tuple[ValidArrayType, list[Any], int]:
    """Generate a tuple of (array_type, elements, index) where index is valid."""
    array_type, elements = draw(array_with_elements(min_size=1))
    # Draw a valid index
    index = draw(st.integers(min_value=0, max_value=len(elements) - 1))
    return array_type, elements, index


@st.composite
def array_with_invalid_index(draw: DrawFn) -> tuple[ValidArrayType, list[Any], int]:
    """Generate a tuple of (array_type, elements, index) where index is invalid."""
    array_type, elements = draw(array_with_elements(min_size=1))
    # Draw an invalid index
    index = draw(st.integers(min_value=len(elements), max_value=len(elements) + 10))
    return array_type, elements, index


@st.composite
def array_with_valid_index_and_new_value(draw: DrawFn) -> tuple[ValidArrayType, list[Any], int, Any]:
    """Generate a tuple of (array_type, elements, index, new_value) where index is valid."""
    array_type, elements = draw(array_with_elements(min_size=1))

    # Draw a valid index
    index = draw(st.integers(min_value=0, max_value=len(elements) - 1))

    # Generate a new value by reusing the array_types strategy that's already defined
    # This avoids the long if-elif-else chain
    new_value = draw(array_types[array_type])

    return array_type, elements, index, new_value


@st.composite
def array_with_invalid_index_and_new_value(draw: DrawFn) -> tuple[ValidArrayType, list[Any], int, Any]:
    """Generate a tuple of (array_type, elements, index, new_value) where index is invalid."""
    array_type, elements = draw(array_with_elements(min_size=1))

    # Draw an invalid index
    index = draw(st.integers(min_value=len(elements), max_value=len(elements) + 10))

    # Generate a new value of appropriate type
    new_value = draw(array_types[array_type])

    return array_type, elements, index, new_value


@pytest.mark.parametrize("array_type", array_types.keys())
def test_fsharp_array_create_empty(array_type: str) -> None:
    """Test creating empty FSharpArray instances with different types."""
    # Create empty array with specified type
    empty_array: Array[Any]
    match array_type:
        case "Int8":
            empty_array = Array[sbyte]()
        case "UInt8":
            empty_array = Array[byte]()
        case "Int16":
            empty_array = Array[int16]()
        case "UInt16":
            empty_array = Array[uint16]()
        case "Int32":
            empty_array = Array[int32]()
        case "UInt32":
            empty_array = Array[uint32]()
        case "Int64":
            empty_array = Array[int64]()
        case "UInt64":
            empty_array = Array[uint64]()
        case "Float32":
            empty_array = Array[float32]()
        case "Float64":
            empty_array = Array[float64]()
        case "String":
            empty_array = Array[str]()
        case _:  # Generic
            empty_array = Array[Any]()

    # Check length
    assert len(empty_array) == 0


@given(array_data=array_with_elements())
def test_fsharp_array_create_with_elements(array_data: tuple[str, list[Any]]) -> None:
    """Test creating FSharpArray instances with elements."""
    array_type, elements = array_data

    # Create array with the given elements and type
    arr: Array[Any]
    match array_type:
        case "Int8":
            arr = Array[sbyte](elements)
        case "UInt8":
            arr = Array[byte](elements)
        case "Int16":
            arr = Array[int16](elements)
        case "UInt16":
            arr = Array[uint16](elements)
        case "Int32":
            arr = Array[int32](elements)
        case "UInt32":
            arr = Array[uint32](elements)
        case "Int64":
            arr = Array[int64](elements)
        case "UInt64":
            arr = Array[uint64](elements)
        case "Float32":
            arr = Array[float32](elements)
        case "Float64":
            arr = Array[float64](elements)
        case "String":
            arr = Array[str](elements)
        case _:  # Generic
            arr = Array[Any](elements)

    # Check length
    assert len(arr) == len(elements)

    # Check each element
    for i, element in enumerate(elements):
        assert arr[i] == element


@given(
    input_data=st.lists(anything, min_size=1, max_size=20),
    invalid_type=st.text().filter(lambda x: x not in array_types.keys()),
)
def test_fsharp_array_invalid_type(input_data: list[Any], invalid_type: str) -> None:
    """Test creating FSharpArray with an invalid array_type string defaults to Generic."""
    try:
        # Create the array with invalid type
        arr: Array[Any] = Array[Any](input_data)

        # Verify the array contains the same input data
        assert list(arr) == input_data
    except Exception as e:
        pytest.fail(f"Creating FSharpArray with invalid type raised unexpected error: {e}")


def test_fsharp_cons_invalid_type() -> None:
    """Test creating FSharpCons with an invalid array_type string defaults to Generic."""
    try:
        cons: array.FSharpCons[Any] = array.FSharpCons("AnotherInvalidType")  # type: ignore
        # The array_type attribute should be accessible and reflect the default
        assert cons.array_type == "Generic"

        # Test allocation using the defaulted generic constructor
        # Note: allocate only sets capacity, not initialized values
        allocated_arr = cons.allocate(3)
        assert len(allocated_arr) == 0  # Length is 0 because no elements are initialized

        # Now test with array.create which actually initializes values
        created_arr = array.create(3, None)
        assert len(created_arr) == 3
        assert created_arr[0] is None  # Default for generic allocation
        created_arr[0] = "works"  # Should allow setting different types
        assert created_arr[0] == "works"
    except Exception as e:
        pytest.fail(f"Creating/using FSharpCons with invalid type raised unexpected error: {e}")


@given(array_data=array_with_valid_index())
def test_fsharp_array_getitem(array_data: tuple[str, list[Any], int]) -> None:
    """Test getting items from FSharpArray using hypothesis."""
    array_type, elements, index = array_data

    # Create array with the given elements and type
    arr: Array[Any]
    match array_type:
        case "Int8":
            arr = Array[sbyte](elements)
        case "UInt8":
            arr = Array[byte](elements)
        case "Int16":
            arr = Array[int16](elements)
        case "UInt16":
            arr = Array[uint16](elements)
        case "Int32":
            arr = Array[int32](elements)
        case "UInt32":
            arr = Array[uint32](elements)
        case "Int64":
            arr = Array[int64](elements)
        case "UInt64":
            arr = Array[uint64](elements)
        case "Float32":
            arr = Array[float32](elements)
        case "Float64":
            arr = Array[float64](elements)
        case "String":
            arr = Array[str](elements)
        case _:  # Generic
            arr = Array[Any](elements)

    # Get the expected value using Python's list indexing
    expected_value = elements[index]

    # Test getting item from FSharpArray
    actual_value = arr[index]

    # Handle float comparisons
    if array_type in ["Float32", "Float64"]:
        assert actual_value == pytest.approx(expected_value)  # type: ignore
    else:
        assert actual_value == expected_value


@given(array_data=array_with_invalid_index())
def test_fsharp_array_getitem_out_of_range(array_data: tuple[str, list[Any], int]) -> None:
    """Test getting items with out-of-range indices using hypothesis."""
    array_type, elements, index = array_data

    # Create array with the given elements and type
    arr: Array[Any]
    match array_type:
        case "Int8":
            arr = Array[sbyte](elements)
        case "UInt8":
            arr = Array[byte](elements)
        case "Int16":
            arr = Array[int16](elements)
        case "UInt16":
            arr = Array[uint16](elements)
        case "Int32":
            arr = Array[int32](elements)
        case "UInt32":
            arr = Array[uint32](elements)
        case "Int64":
            arr = Array[int64](elements)
        case "UInt64":
            arr = Array[uint64](elements)
        case "Float32":
            arr = Array[float32](elements)
        case "Float64":
            arr = Array[float64](elements)
        case "String":
            arr = Array[str](elements)
        case _:  # Generic
            arr = Array[Any](elements)

    # Test out-of-range indices
    with pytest.raises(IndexError):
        _ = arr[index]


@given(array_data=array_with_valid_index_and_new_value())
def test_fsharp_array_setitem(array_data: tuple[str, list[Any], int, Any]) -> None:
    """Test setting items in FSharpArray using hypothesis."""
    array_type, elements, index, new_value = array_data

    # Create array with the given elements and type
    arr: Array[Any]
    match array_type:
        case "Int8":
            arr = Array[sbyte](elements)
        case "UInt8":
            arr = Array[byte](elements)
        case "Int16":
            arr = Array[int16](elements)
        case "UInt16":
            arr = Array[uint16](elements)
        case "Int32":
            arr = Array[int32](elements)
        case "UInt32":
            arr = Array[uint32](elements)
        case "Int64":
            arr = Array[int64](elements)
        case "UInt64":
            arr = Array[uint64](elements)
        case "Float32":
            arr = Array[float32](elements)
        case "Float64":
            arr = Array[float64](elements)
        case "String":
            arr = Array[str](elements)
        case _:  # Generic
            arr = Array[Any](elements)

    # Set the new value
    arr[index] = new_value

    # Verify the value was set correctly
    if array_type in ["Float32", "Float64"]:
        assert arr[index] == pytest.approx(new_value)  # type: ignore
    else:
        assert arr[index] == new_value

    # Verify other elements remain unchanged
    for i in range(len(elements)):
        if i != index:
            if array_type in ["Float32", "Float64"]:
                assert arr[i] == pytest.approx(elements[i])  # type: ignore
            else:
                assert arr[i] == elements[i]


@given(array_data=array_with_invalid_index_and_new_value())
def test_fsharp_array_setitem_out_of_range(array_data: tuple[str, list[Any], int, Any]) -> None:
    """Test setting items with out-of-range indices using hypothesis."""
    array_type, elements, index, new_value = array_data

    arr: Array[Any]
    # Create array with the given elements and type
    match array_type:
        case "Int8":
            arr = Array[sbyte](elements)
        case "UInt8":
            arr = Array[byte](elements)
        case "Int16":
            arr = Array[int16](elements)
        case "UInt16":
            arr = Array[uint16](elements)
        case "Int32":
            arr = Array[int32](elements)
        case "UInt32":
            arr = Array[uint32](elements)
        case "Int64":
            arr = Array[int64](elements)
        case "UInt64":
            arr = Array[uint64](elements)
        case "Float32":
            arr = Array[float32](elements)
        case "Float64":
            arr = Array[float64](elements)
        case "String":
            arr = Array[str](elements)
        case _:  # Generic
            arr = Array[Any](elements)

    # Test out-of-range indices
    with pytest.raises(IndexError):
        arr[index] = new_value


def test_fsharp_array_mixed_types() -> None:
    """Test FSharpArray with mixed data types (Generic)."""
    mixed_list = [1, "hello", 3.14, True, None, sbyte(5)]
    arr: Array[Any] = Array[Any](mixed_list)

    # Check length
    assert len(arr) == len(mixed_list)

    # Check __getitem__
    assert arr[0] == 1
    assert arr[1] == "hello"
    assert arr[2] == 3.14
    assert arr[3] is True
    assert arr[4] is None
    assert arr[5] == sbyte(5)

    # Check __setitem__ with different types
    arr[0] = "world"
    assert arr[0] == "world"

    arr[1] = False
    assert arr[1] is False

    arr[4] = 100
    assert arr[4] == 100

    # Check length again after setting
    assert len(arr) == len(mixed_list)


@given(elements=st.lists(st.integers(min_value=-128, max_value=127), min_size=1, max_size=10))
def test_fsharp_array_map_int8(elements: list[int]) -> None:
    """Test mapping Int8 array by doubling values."""
    # Convert integers to sbyte
    sbyte_elements = [sbyte(x) for x in elements]

    # Create the array
    int8_array: Array[sbyte] = Array[sbyte](sbyte_elements)

    # Define the mapping function
    def double_value(x: sbyte) -> sbyte:
        return sbyte(x * 2)

    # Map the array
    mapped_array = int8_array.map(double_value)

    # Check results
    assert len(mapped_array) == len(elements)
    for i, original in enumerate(sbyte_elements):
        assert mapped_array[i] == sbyte(original * 2)


@given(elements=st.lists(st.integers(min_value=0, max_value=127), min_size=1, max_size=10))
def test_fsharp_array_map_uint8(elements: list[int]) -> None:
    """Test mapping UInt8 array by doubling values."""
    # Convert integers to byte
    byte_elements = [byte(x) for x in elements]

    # Create the array
    uint8_array: Array[byte] = Array[byte](byte_elements)

    # Define the mapping function
    def double_value(x: byte) -> byte:
        return byte(x * 2)

    # Map the array
    mapped_array = uint8_array.map(double_value)

    # Check results
    assert len(mapped_array) == len(elements)
    for i, original in enumerate(byte_elements):
        assert mapped_array[i] == byte(original * 2)


@given(elements=st.lists(st.integers(min_value=-2147483648, max_value=2147483647), min_size=1, max_size=10))
def test_fsharp_array_map_int32(elements: list[int]) -> None:
    """Test mapping Int32 array by doubling values."""
    # Convert integers to int32
    int32_elements = [int32(x) for x in elements]

    # Create the array
    int32_array: Array[int32] = Array[int32](int32_elements)

    # Define the mapping function
    def double_value(x: int32) -> int32:
        return int32(x * 2)

    # Map the array
    mapped_array = int32_array.map(double_value)

    # Check results
    assert len(mapped_array) == len(elements)
    for i, original in enumerate(int32_elements):
        assert mapped_array[i] == int32(original * 2)


@given(elements=st.lists(st.floats(allow_nan=False, allow_infinity=False), min_size=1, max_size=10))
def test_fsharp_array_map_float32(elements: list[float]) -> None:
    """Test mapping Float32 array by doubling values."""
    # Convert floats to float32
    float32_elements = [float32(x) for x in elements]

    # Create the array
    float32_array: Array[float32] = Array[float32](float32_elements)

    # Define the mapping function
    def double_value(x: float32) -> float32:
        return float32(x * 2.0)

    # Map the array
    mapped_array = float32_array.map(double_value)

    # Check results
    assert len(mapped_array) == len(elements)
    for i, original in enumerate(float32_elements):
        assert mapped_array[i] == pytest.approx(float32(original * 2.0))  # type: ignore


@given(elements=st.lists(st.floats(allow_nan=False, allow_infinity=False), min_size=1, max_size=10))
def test_fsharp_array_map_float64(elements: list[float]) -> None:
    """Test mapping Float64 array by doubling values."""
    # Convert floats to float64
    float64_elements = [float64(x) for x in elements]

    # Create the array
    float64_array: Array[float64] = Array[float64](float64_elements)

    # Define the mapping function
    def double_value(x: float64) -> float64:
        return float64(x * 2.0)

    # Map the array
    mapped_array = float64_array.map(double_value)

    # Check results
    assert len(mapped_array) == len(elements)
    for i, original in enumerate(float64_elements):
        assert mapped_array[i] == pytest.approx(float64(original * 2.0))  # type: ignore


@given(elements=st.lists(st.text(), min_size=1, max_size=10))
def test_fsharp_array_map_string(elements: list[str]) -> None:
    """Test mapping String array by duplicating each string."""
    # Create the array
    string_array: Array[str] = Array[str](elements)

    # Define the mapping function
    def duplicate_string(x: str) -> str:
        return x + x

    # Map the array
    mapped_array = string_array.map(duplicate_string)

    # Check results
    assert len(mapped_array) == len(elements)
    for i, original in enumerate(elements):
        assert mapped_array[i] == original + original


@given(elements=st.lists(st.one_of(st.integers(), st.text(), st.booleans(), st.none()), min_size=1, max_size=10))
def test_fsharp_array_map_generic(elements: list[Any]) -> None:
    """Test mapping Generic array by converting elements to strings."""
    # Create the array
    generic_array: Array[Any] = Array[Any](elements)

    # Define the mapping function
    def to_string(x: Any) -> str:
        return f"item: {x}"

    # Map the array
    mapped_array = generic_array.map(to_string)

    # Check results
    assert len(mapped_array) == len(elements)
    for i, original in enumerate(elements):
        assert mapped_array[i] == f"item: {original}"


@given(
    elements=st.lists(st.integers(min_value=-42, max_value=42), min_size=1, max_size=10),
)
def test_fsharp_array_map_with_constructor(elements: list[int]) -> None:
    """Test mapping an Int8 array to Int32 using a constructor."""
    # Convert integers to sbyte
    sbyte_elements = [sbyte(x) for x in elements]

    # Create the array
    int8_array: Array[sbyte] = Array[sbyte](sbyte_elements)

    # Create a constructor for Int32
    int32_cons: array.FSharpCons[int32] = array.FSharpCons("Int32")

    # Define the mapping function
    def to_int32(x: sbyte) -> int32:
        return int32(x * 3)

    # Map the array using the constructor
    mapped_array = int8_array.map(to_int32, int32_cons)

    # Check results
    assert len(mapped_array) == len(elements)
    for i, original in enumerate(sbyte_elements):
        assert mapped_array[i] == int32(original * 3)


@given(
    elements=st.lists(st.integers(min_value=-128, max_value=127), min_size=1, max_size=10),
)
def test_fsharp_array_map_to_float(elements: list[int]) -> None:
    """Test mapping an Int8 array to Float64 using a constructor."""
    # Convert integers to sbyte
    sbyte_elements = [sbyte(x) for x in elements]

    # Create the array
    int8_array: Array[sbyte] = Array[sbyte](sbyte_elements)

    # Create a constructor for Float64
    float64_cons: array.FSharpCons[float64] = array.FSharpCons("Float64")

    # Define the mapping function
    def to_float64(x: sbyte) -> float64:
        return float64(float(x) * 1.5)

    # Map the array using the constructor
    mapped_array = int8_array.map(to_float64, float64_cons)

    # Check results
    assert len(mapped_array) == len(elements)
    for i, original in enumerate(sbyte_elements):
        assert mapped_array[i] == pytest.approx(float64(float(original) * 1.5))  # type: ignore


@given(
    elements=st.lists(st.integers(min_value=-128, max_value=127), min_size=1, max_size=10),
)
def test_fsharp_array_map_to_string(elements: list[int]) -> None:
    """Test mapping an Int8 array to String."""
    # Convert integers to sbyte
    sbyte_elements = [sbyte(x) for x in elements]

    # Create the array
    int8_array: Array[sbyte] = Array[sbyte](sbyte_elements)

    # Create a constructor for String
    string_cons: array.FSharpCons[str] = array.FSharpCons("String")

    # Define the mapping function
    def to_string(x: sbyte) -> str:
        return f"Value: {x}"

    # Map the array using the constructor
    mapped_array = int8_array.map(to_string, string_cons)

    # Check results
    assert len(mapped_array) == len(elements)
    for i, original in enumerate(sbyte_elements):
        assert mapped_array[i] == f"Value: {original}"


def test_fsharp_array_map_error_handling() -> None:
    """Test error handling within the map function's callback."""
    int_array: Array[int32] = Array[int32]([int32(1), int32(2), int32(3)])

    def faulty_mapper(x: int32) -> int32:
        if x == 2:
            raise ValueError("Error during mapping")
        return x * 10

    with pytest.raises(ValueError, match="Error during mapping"):
        # The error should propagate out of the map call
        _ = int_array.map(faulty_mapper)


def test_fsharp_array_filter() -> None:
    """Test the filter function of FSharpArray."""
    # Create arrays with elements
    int32_array: Array[int32] = Array[int32]([int32(1), int32(2), int32(3), int32(4)])
    float32_array: Array[float32] = Array[float32]([float32(1.1), float32(-2.2), float32(3.3), float32(0.0)])
    float64_array: Array[float64] = Array[float64]([float64(1.1), float64(-2.2), float64(3.3), float64(0.0)])
    string_array: Array[str] = Array[str](["a", "bb", "ccc", "d"])
    generic_array: Array[Any] = Array[Any]([1, "a", True, 2.0, sbyte(5)])
    empty_array: Array[Any] = Array[Any]([])

    # Test filtering Int32 (keep even numbers)
    filtered_int32 = int32_array.filter(lambda x: x % 2 == 0)
    assert len(filtered_int32) == 2
    assert filtered_int32[0] == int32(2)
    assert filtered_int32[1] == int32(4)

    # Test filtering Float32 (keep positive values)
    filtered_float32 = float32_array.filter(lambda x: x > 0)
    assert len(filtered_float32) == 2
    assert filtered_float32[0] == pytest.approx(1.1)  # type: ignore
    assert filtered_float32[1] == pytest.approx(3.3)  # type: ignore

    # Test filtering Float64 (keep non-zero values)
    filtered_float64 = float64_array.filter(lambda x: x != 0.0)
    assert len(filtered_float64) == 3
    assert filtered_float64[0] == pytest.approx(1.1)  # type: ignore
    assert filtered_float64[1] == pytest.approx(-2.2)  # type: ignore
    assert filtered_float64[2] == pytest.approx(3.3)  # type: ignore

    # Test filtering String (keep length > 1)
    filtered_string = string_array.filter(lambda x: len(x) > 1)
    assert len(filtered_string) == 2
    assert filtered_string[0] == "bb"
    assert filtered_string[1] == "ccc"

    # Test filtering Generic (keep integers)
    filtered_generic = generic_array.filter(lambda x: isinstance(x, int) and not isinstance(x, bool))
    assert len(filtered_generic) == 1
    assert filtered_generic[0] == 1  # Note: sbyte(5) is not an int instance

    # Test filtering - keep all
    filtered_keep_all = int32_array.filter(lambda x: True)
    assert len(filtered_keep_all) == 4
    assert filtered_keep_all[0] == int32(1)
    assert filtered_keep_all[1] == int32(2)
    assert filtered_keep_all[2] == int32(3)
    assert filtered_keep_all[3] == int32(4)

    # Test filtering - keep none
    filtered_keep_none = int32_array.filter(lambda x: False)
    assert len(filtered_keep_none) == 0

    # Test filtering empty array
    filtered_empty = empty_array.filter(lambda x: True)
    assert len(filtered_empty) == 0


def test_fsharp_array_filter_error_handling() -> None:
    """Test error handling within the filter function's predicate."""
    string_array: Array[str] = Array[str](["a", "b", "c"])

    def faulty_predicate(x: str) -> bool:
        if x == "b":
            raise ValueError("Error during filtering")
        return len(x) == 1

    with pytest.raises(ValueError, match="Error during filtering"):
        # The error should propagate out of the filter call
        _ = string_array.filter(faulty_predicate)


@pytest.mark.parametrize("array_type", ["Int8", "Int32", "Float64", "String", "Generic"])
def test_fsharp_array_append(array_type: ValidArrayType) -> None:
    """Test appending two FSharpArrays of the same type."""
    # Create arrays of the same type
    array1: Array[Any]
    array2: Array[Any]
    elements1: list[Any]
    elements2: list[Any]
    match array_type:
        case "Int8":
            elements1 = [sbyte(1), sbyte(2), sbyte(3)]
            elements2 = [sbyte(4), sbyte(5)]
            array1 = Array[sbyte](elements1)
            array2 = Array[sbyte](elements2)
        case "Int32":
            elements1 = [int32(1), int32(2), int32(3)]
            elements2 = [int32(4), int32(5)]
            array1 = Array[int32](elements1)
            array2 = Array[int32](elements2)
        case "Float64":
            elements1 = [float64(1.1), float64(2.2)]
            elements2 = [float64(3.3), float64(4.4), float64(5.5)]
            array1 = Array[float64](elements1)
            array2 = Array[float64](elements2)
        case "String":
            elements1 = ["a", "b", "c"]
            elements2 = ["d", "e"]
            array1 = Array[str](elements1)
            array2 = Array[str](elements2)
        case _:  # Generic
            elements1 = [1, "a", True]
            elements2 = [False, 2]
            array1 = Array[Any](elements1)
            array2 = Array[Any](elements2)

    # Append arrays
    result = array.append(array1, array2)

    # Check length
    assert len(result) == len(elements1) + len(elements2)

    # Check each element
    for i, element in enumerate(elements1):
        if array_type in ["Float32", "Float64"]:
            assert result[i] == pytest.approx(element)  # type: ignore
        else:
            assert result[i] == element

    for i, element in enumerate(elements2):
        if array_type in ["Float32", "Float64"]:
            assert result[i + len(elements1)] == pytest.approx(element)  # type: ignore
        else:
            assert result[i + len(elements1)] == element


# Test Int8 arrays
@given(elements=st.lists(st.integers(min_value=-128, max_value=127), min_size=0))
def test_int8_array_create(elements: list[int]) -> None:
    """Test creating Int8 arrays."""
    sbyte_elements = [sbyte(x) for x in elements]
    arr: Array[sbyte] = Array[sbyte](sbyte_elements)
    assert len(arr) == len(elements)
    for i, element in enumerate(sbyte_elements):
        assert arr[i] == element


@given(elements=st.lists(st.integers(min_value=-128, max_value=127), min_size=1))
def test_int8_array_getitem(elements: list[int]) -> None:
    """Test getting items from Int8 arrays."""
    sbyte_elements = [sbyte(x) for x in elements]
    arr: Array[sbyte] = Array[sbyte](sbyte_elements)
    for i, element in enumerate(sbyte_elements):
        assert arr[i] == element


@given(elements=st.lists(st.integers(min_value=-128, max_value=127), min_size=1))
def test_int8_array_setitem(elements: list[int]) -> None:
    """Test setting items in Int8 arrays."""
    sbyte_elements = [sbyte(x) for x in elements]
    arr: Array[sbyte] = Array[sbyte](sbyte_elements)
    new_value = sbyte(42)
    arr[0] = new_value
    assert arr[0] == new_value
    for i in range(1, len(elements)):
        assert arr[i] == sbyte_elements[i]


# Test UInt8 arrays
@given(elements=st.lists(st.integers(min_value=0, max_value=255), min_size=0))
def test_uint8_array_create(elements: list[int]) -> None:
    """Test creating UInt8 arrays."""
    byte_elements = [byte(x) for x in elements]
    arr: Array[byte] = Array[byte](byte_elements)
    assert len(arr) == len(elements)
    for i, element in enumerate(byte_elements):
        assert arr[i] == element


@given(elements=st.lists(st.integers(min_value=0, max_value=255), min_size=1))
def test_uint8_array_getitem(elements: list[int]) -> None:
    """Test getting items from UInt8 arrays."""
    byte_elements = [byte(x) for x in elements]
    arr: Array[byte] = Array[byte](byte_elements)
    for i, element in enumerate(byte_elements):
        assert arr[i] == element


@given(elements=st.lists(st.integers(min_value=0, max_value=255), min_size=1))
def test_uint8_array_setitem(elements: list[int]) -> None:
    """Test setting items in UInt8 arrays."""
    byte_elements = [byte(x) for x in elements]
    arr: Array[byte] = Array[byte](byte_elements)
    new_value = byte(42)
    arr[0] = new_value
    assert arr[0] == new_value
    for i in range(1, len(elements)):
        assert arr[i] == byte_elements[i]


# Test Int32 arrays
@given(elements=st.lists(st.integers(min_value=-2147483648, max_value=2147483647), min_size=0))
def test_int32_array_create(elements: list[int]) -> None:
    """Test creating Int32 arrays."""
    int32_elements = [int32(x) for x in elements]
    arr: Array[int32] = Array[int32](int32_elements)
    assert len(arr) == len(elements)
    for i, element in enumerate(int32_elements):
        assert arr[i] == element


@given(elements=st.lists(st.integers(min_value=-2147483648, max_value=2147483647), min_size=1))
def test_int32_array_getitem(elements: list[int]) -> None:
    """Test getting items from Int32 arrays."""
    int32_elements = [int32(x) for x in elements]
    arr: Array[int32] = Array[int32](int32_elements)
    for i, element in enumerate(int32_elements):
        assert arr[i] == element


@given(elements=st.lists(st.integers(min_value=-2147483648, max_value=2147483647), min_size=1))
def test_int32_array_setitem(elements: list[int]) -> None:
    """Test setting items in Int32 arrays."""
    int32_elements = [int32(x) for x in elements]
    arr: Array[int32] = Array[int32](int32_elements)
    new_value = int32(42)
    arr[0] = new_value
    assert arr[0] == new_value
    for i in range(1, len(elements)):
        assert arr[i] == int32_elements[i]


# Test Float32 arrays
@given(elements=st.lists(st.floats(allow_nan=False, allow_infinity=False), min_size=0))
def test_float32_array_create(elements: list[float]) -> None:
    """Test creating Float32 arrays."""
    float32_elements = [float32(x) for x in elements]
    arr: Array[float32] = Array[float32](float32_elements)
    assert len(arr) == len(elements)
    for i, element in enumerate(float32_elements):
        assert arr[i] == pytest.approx(element)  # type: ignore


@given(elements=st.lists(st.floats(allow_nan=False, allow_infinity=False), min_size=1))
def test_float32_array_getitem(elements: list[float]) -> None:
    """Test getting items from Float32 arrays."""
    float32_elements = [float32(x) for x in elements]
    arr: Array[float32] = Array[float32](float32_elements)
    for i, element in enumerate(float32_elements):
        assert arr[i] == pytest.approx(element)  # type: ignore


@given(elements=st.lists(st.floats(allow_nan=False, allow_infinity=False), min_size=1))
def test_float32_array_setitem(elements: list[float]) -> None:
    """Test setting items in Float32 arrays."""
    float32_elements = [float32(x) for x in elements]
    arr: Array[float32] = Array[float32](float32_elements)
    new_value = float32(42.0)
    arr[0] = new_value
    assert arr[0] == pytest.approx(new_value)  # type: ignore
    for i in range(1, len(elements)):
        assert arr[i] == pytest.approx(float32_elements[i])  # type: ignore


# Test Float64 arrays
@given(elements=st.lists(st.floats(allow_nan=False, allow_infinity=False), min_size=0))
def test_float64_array_create(elements: list[float]) -> None:
    """Test creating Float64 arrays."""
    float64_elements = [float64(x) for x in elements]
    arr: Array[float64] = Array[float64](float64_elements)
    assert len(arr) == len(elements)
    for i, element in enumerate(float64_elements):
        assert arr[i] == pytest.approx(element)  # type: ignore


@given(elements=st.lists(st.floats(allow_nan=False, allow_infinity=False), min_size=1))
def test_float64_array_getitem(elements: list[float]) -> None:
    """Test getting items from Float64 arrays."""
    float64_elements = [float64(x) for x in elements]
    arr: Array[float64] = Array[float64](float64_elements)
    for i, element in enumerate(float64_elements):
        assert arr[i] == pytest.approx(element)  # type: ignore


@given(elements=st.lists(st.floats(allow_nan=False, allow_infinity=False), min_size=1))
def test_float64_array_setitem(elements: list[float]) -> None:
    """Test setting items in Float64 arrays."""
    float64_elements = [float64(x) for x in elements]
    arr: Array[float64] = Array[float64](float64_elements)
    new_value = float64(42.0)
    arr[0] = new_value
    assert arr[0] == pytest.approx(new_value)  # type: ignore
    for i in range(1, len(elements)):
        assert arr[i] == pytest.approx(float64_elements[i])  # type: ignore


# Test String arrays
@given(elements=st.lists(st.text(), min_size=0))
def test_string_array_create(elements: list[str]) -> None:
    """Test creating String arrays."""
    arr: Array[str] = Array[str](elements)
    assert len(arr) == len(elements)
    for i, element in enumerate(elements):
        assert arr[i] == element


@given(elements=st.lists(st.text(), min_size=1))
def test_string_array_getitem(elements: list[str]) -> None:
    """Test getting items from String arrays."""
    arr: Array[str] = Array[str](elements)
    for i, element in enumerate(elements):
        assert arr[i] == element


@given(elements=st.lists(st.text(), min_size=1))
def test_string_array_setitem(elements: list[str]) -> None:
    """Test setting items in String arrays."""
    arr: Array[str] = Array[str](elements)
    new_value = "new value"
    arr[0] = new_value
    assert arr[0] == new_value
    for i in range(1, len(elements)):
        assert arr[i] == elements[i]


# Test Generic arrays
@given(elements=st.lists(anything, min_size=0))
def test_generic_array_create(elements: list[Any]) -> None:
    """Test creating Generic arrays."""
    arr: Array[Any] = Array[Any](elements)
    assert len(arr) == len(elements)
    for i, element in enumerate(elements):
        assert arr[i] == element


@given(elements=st.lists(anything, min_size=1))
def test_generic_array_getitem(elements: list[Any]) -> None:
    """Test getting items from Generic arrays."""
    arr: Array[Any] = Array[Any](elements)
    for i, element in enumerate(elements):
        assert arr[i] == element


@given(elements=st.lists(anything, min_size=1))
def test_generic_array_setitem(elements: list[Any]) -> None:
    """Test setting items in Generic arrays."""
    arr: Array[Any] = Array[Any](elements)
    new_value = "new value"
    arr[0] = new_value
    assert arr[0] == new_value
    for i in range(1, len(elements)):
        assert arr[i] == elements[i]


# Test array operations
def test_array_map() -> None:
    """Test mapping arrays."""
    # Test Int8 array mapping
    int8_arr: Array[sbyte] = Array[sbyte]([sbyte(1), sbyte(2), sbyte(3)])
    mapped_int8 = int8_arr.map(lambda x: sbyte(x * 2))
    assert len(mapped_int8) == 3
    assert mapped_int8[0] == sbyte(2)
    assert mapped_int8[1] == sbyte(4)
    assert mapped_int8[2] == sbyte(6)

    # Test Float32 array mapping
    float32_arr: Array[float32] = Array[float32]([float32(1.1), float32(2.2), float32(3.3)])
    mapped_float32 = float32_arr.map(lambda x: float32(x * 2.0))
    assert len(mapped_float32) == 3
    assert mapped_float32[0] == pytest.approx(float32(2.2))  # type: ignore
    assert mapped_float32[1] == pytest.approx(float32(4.4))  # type: ignore
    assert mapped_float32[2] == pytest.approx(float32(6.6))  # type: ignore

    # Test String array mapping
    string_arr: Array[str] = Array[str](["a", "b", "c"])
    mapped_string = string_arr.map(lambda x: x + x)
    assert len(mapped_string) == 3
    assert mapped_string[0] == "aa"
    assert mapped_string[1] == "bb"
    assert mapped_string[2] == "cc"


def test_array_filter() -> None:
    """Test filtering arrays."""
    # Test Int8 array filtering
    int8_arr: Array[sbyte] = Array[sbyte]([sbyte(1), sbyte(2), sbyte(3), sbyte(4)])
    filtered_int8 = int8_arr.filter(lambda x: x % 2 == 0)
    assert len(filtered_int8) == 2
    assert filtered_int8[0] == sbyte(2)
    assert filtered_int8[1] == sbyte(4)

    # Test Float32 array filtering
    float32_arr: Array[float32] = Array[float32]([float32(1.1), float32(-2.2), float32(3.3), float32(0.0)])
    filtered_float32 = float32_arr.filter(lambda x: x > 0)
    assert len(filtered_float32) == 2
    assert filtered_float32[0] == pytest.approx(float32(1.1))  # type: ignore
    assert filtered_float32[1] == pytest.approx(float32(3.3))  # type: ignore

    # Test String array filtering
    string_arr: Array[str] = Array[str](["a", "bb", "ccc", "d"])
    filtered_string = string_arr.filter(lambda x: len(x) > 1)
    assert len(filtered_string) == 2
    assert filtered_string[0] == "bb"
    assert filtered_string[1] == "ccc"


def test_array_append() -> None:
    """Test appending arrays."""
    # Test Int8 array appending
    int8_arr1: Array[sbyte] = Array[sbyte]([sbyte(1), sbyte(2), sbyte(3)])
    int8_arr2: Array[sbyte] = Array[sbyte]([sbyte(4), sbyte(5)])
    result_int8 = array.append(int8_arr1, int8_arr2)
    assert len(result_int8) == 5
    assert result_int8[0] == sbyte(1)
    assert result_int8[1] == sbyte(2)
    assert result_int8[2] == sbyte(3)
    assert result_int8[3] == sbyte(4)
    assert result_int8[4] == sbyte(5)

    # Test Float32 array appending
    float32_arr1: Array[float32] = Array[float32]([float32(1.1), float32(2.2)])
    float32_arr2: Array[float32] = Array[float32]([float32(3.3), float32(4.4), float32(5.5)])
    result_float32 = array.append(float32_arr1, float32_arr2)
    assert len(result_float32) == 5
    assert result_float32[0] == pytest.approx(float32(1.1))  # type: ignore
    assert result_float32[1] == pytest.approx(float32(2.2))  # type: ignore
    assert result_float32[2] == pytest.approx(float32(3.3))  # type: ignore
    assert result_float32[3] == pytest.approx(float32(4.4))  # type: ignore
    assert result_float32[4] == pytest.approx(float32(5.5))  # type: ignore

    # Test String array appending
    string_arr1: Array[str] = Array[str](["a", "b", "c"])
    string_arr2: Array[str] = Array[str](["d", "e"])
    result_string = array.append(string_arr1, string_arr2)
    assert len(result_string) == 5
    assert result_string[0] == "a"
    assert result_string[1] == "b"
    assert result_string[2] == "c"
    assert result_string[3] == "d"
    assert result_string[4] == "e"


def test_array_append_typed_and_generic_storage() -> None:
    """Test appending a typed array and an array with generic storage."""
    typed_arr: Array[byte] = Array[byte]([byte(1), byte(2)])
    generic_arr: Array[Any] = Array[Any]([byte(3)])
    assert list(array.append(typed_arr, generic_arr)) == [1, 2, 3]
    assert list(array.append(generic_arr, typed_arr)) == [3, 1, 2]
    assert list(array.append(generic_arr, generic_arr, array.FSharpCons[byte]("UInt8"))) == [3, 3]

    int32_arr: Array[int32] = Array[int32]([1, 2])
    with pytest.raises(ValueError):
        array.append(typed_arr, int32_arr)


def test_array_concat_typed_and_generic_storage() -> None:
    """Test concatenating typed arrays and arrays with generic storage."""
    typed_arr: Array[byte] = Array[byte]([byte(1), byte(2)])
    generic_arr: Array[Any] = Array[Any]([byte(3)])
    assert list(array.concat([typed_arr, generic_arr])) == [1, 2, 3]
    assert list(array.concat([generic_arr, typed_arr])) == [3, 1, 2]
    assert list(array.concat([generic_arr, generic_arr], array.FSharpCons[byte]("UInt8"))) == [3, 3]


def test_array_append_empty_typed_and_generic_storage() -> None:
    """Test that an empty typed array does not convert the elements of a generic storage."""
    empty_typed: Array[byte] = Array[byte]([])
    generic_arr: Array[Any] = Array[Any]([byte(3)])
    assert isinstance(array.append(generic_arr, empty_typed)[0], byte)
    assert isinstance(array.append(empty_typed, generic_arr)[0], byte)
    assert repr(array.append(empty_typed, Array[Any]([]))) == "UInt8([||])"


def test_array_concat_empty_typed_and_generic_storage() -> None:
    """Test that an empty typed array does not convert the elements of a generic storage."""
    empty_typed: Array[byte] = Array[byte]([])
    generic_arr: Array[Any] = Array[Any]([byte(3)])
    assert isinstance(array.concat([generic_arr, empty_typed])[0], byte)
    assert isinstance(array.concat([empty_typed, generic_arr])[0], byte)
    assert repr(array.concat([empty_typed, Array[Any]([])])) == "UInt8([||])"


def test_array_concat_accepts_iterables() -> None:
    """Test that concat accepts the same inputs as append."""
    typed_arr: Array[byte] = Array[byte]([byte(7)])
    assert list(array.concat([b"ab", typed_arr])) == [97, 98, 7]
    assert list(array.concat([typed_arr, b"ab"])) == [7, 97, 98]
    assert list(array.concat([[1, 2], (3,)])) == [1, 2, 3]


def test_array_append_and_concat_reject_none() -> None:
    """Test that append and concat raise for a null array."""
    arr: Array[int32] = Array[int32]([1])
    none_arr: Any = None
    with pytest.raises(ValueError, match="array2"):
        array.append(arr, none_arr)
    with pytest.raises(ValueError, match="array1"):
        array.append(none_arr, arr)
    with pytest.raises(ValueError, match="array2"):
        arr.append(none_arr)
    with pytest.raises(ValueError, match="arrays"):
        array.concat(none_arr)
    with pytest.raises(TypeError, match="Object reference not set"):
        array.concat([arr, none_arr])


def test_array_error_handling() -> None:
    """Test error handling in array operations."""
    # Test index out of range
    int8_arr: Array[sbyte] = Array[sbyte]([sbyte(1), sbyte(2), sbyte(3)])
    with pytest.raises(IndexError):
        _ = int8_arr[3]
    with pytest.raises(IndexError):
        int8_arr[3] = sbyte(4)

    # Test map error handling
    def faulty_mapper(x: sbyte) -> sbyte:
        if x == sbyte(2):
            raise ValueError("Error during mapping")
        return x * 2

    with pytest.raises(ValueError, match="Error during mapping"):
        _ = int8_arr.map(faulty_mapper)

    # Test filter error handling
    def faulty_predicate(x: sbyte) -> bool:
        if x == sbyte(2):
            raise ValueError("Error during filtering")
        return x > 0

    with pytest.raises(ValueError, match="Error during filtering"):
        _ = int8_arr.filter(faulty_predicate)


def test_find_back_simple():
    arr = Array[int]([1, 2, 3, 4, 5, 2, 1])
    # Find the last even number
    result = arr.find_back(lambda x: x % 2 == 0)
    assert result == 2
    # Free function
    result2 = array.find_back(lambda x: x % 2 == 0, arr)
    assert result2 == 2
    # Find the last 1
    assert arr.find_back(lambda x: x == 1) == 1
    # Find the last 5
    assert arr.find_back(lambda x: x == 5) == 5
    # Error if not found
    with pytest.raises(Exception):
        arr.find_back(lambda x: x == 42)
    with pytest.raises(Exception):
        array.find_back(lambda x: x == 42, arr)


@given(elements=st.lists(st.integers(), min_size=1))
def test_find_back_property(elements: list[int]) -> None:
    arr = Array[int](elements)
    # Find the last element (should always succeed)
    assert arr.find_back(lambda x: True) == elements[-1]
    # Find the last even, if any
    evens = [x for x in elements if x % 2 == 0]
    if evens:
        assert arr.find_back(lambda x: x % 2 == 0) == evens[-1]
    else:
        with pytest.raises(Exception):
            arr.find_back(lambda x: x % 2 == 0)


def test_pick_simple():
    """Test the pick function of FSharpArray."""
    arr = Array[int]([1, 2, 3, 4, 5])

    # Pick the first even number
    result: int = arr.pick(lambda x: x if x % 2 == 0 else None)
    assert result == 2

    # Free function
    result2 = array.pick(lambda x: x if x % 2 == 0 else None, arr)
    assert result2 == 2

    # Pick the first number greater than 3
    assert arr.pick(lambda x: x if x > 3 else None) == 4

    # Error if not found
    with pytest.raises(Exception):
        arr.pick(lambda x: x if x > 10 else None)
    with pytest.raises(Exception):
        array.pick(lambda x: x if x > 10 else None, arr)


def test_try_pick_simple():
    """Test the try_pick function of FSharpArray."""
    arr = Array[int]([1, 2, 3, 4, 5])

    # Try pick the first even number
    result = arr.try_pick(lambda x: x if x % 2 == 0 else None)
    assert result == 2

    # Free function
    result2 = array.try_pick(lambda x: x if x % 2 == 0 else None, arr)
    assert result2 == 2

    # Try pick the first number greater than 3
    assert arr.try_pick(lambda x: x if x > 3 else None) == 4

    # Return None if not found
    assert arr.try_pick(lambda x: x if x > 10 else None) is None
    assert array.try_pick(lambda x: x if x > 10 else None, arr) is None


def test_resize_extend_with_default():
    # Test extending array with default values
    arr = Array[int32]([1, 2, 3])
    arr.resize(5)
    assert len(arr) == 5
    assert arr[0] == 1
    assert arr[1] == 2
    assert arr[2] == 3
    assert arr[3] == 0  # Default value for Int32
    assert arr[4] == 0  # Default value for Int32


def test_resize_extend_with_value():
    # Test extending array with custom value
    arr = Array[int32]([1, 2, 3])
    arr.resize(5, int32(42))
    assert len(arr) == 5
    assert arr[0] == 1
    assert arr[1] == 2
    assert arr[2] == 3
    assert arr[3] == 42
    assert arr[4] == 42


def test_resize_truncate():
    # Test truncating array
    arr = Array[int32]([1, 2, 3, 4, 5])
    arr.resize(3)
    assert len(arr) == 3
    assert arr[0] == 1
    assert arr[1] == 2
    assert arr[2] == 3


def test_resize_same_size():
    # Test resizing to same size
    arr = Array[int32]([1, 2, 3])
    arr.resize(3)
    assert len(arr) == 3
    assert arr[0] == 1
    assert arr[1] == 2
    assert arr[2] == 3


def test_resize_empty():
    # Test resizing empty array
    arr = Array[int32]([])
    arr.resize(3)
    assert len(arr) == 3
    assert arr[0] == 0
    assert arr[1] == 0
    assert arr[2] == 0


def test_resize_to_zero():
    # Test resizing to zero
    arr = Array[int32]([1, 2, 3])
    arr.resize(0)
    assert len(arr) == 0


def test_resize_generic_array():
    # Test resizing generic array
    arr = Array[Any]([1, "two", 3.0])
    arr.resize(5)
    assert len(arr) == 5
    assert arr[0] == 1
    assert arr[1] == "two"
    assert arr[2] == 3.0
    assert arr[3] is None  # Default value for generic array
    assert arr[4] is None  # Default value for generic array


def test_indexed():
    # Test indexed with integers
    arr = Array[int32]([int32(10), int32(20), int32(30)])
    result = arr.indexed()
    expected = [(0, int32(10)), (1, int32(20)), (2, int32(30))]
    assert len(result) == len(expected)
    for i, (idx, val) in enumerate(expected):
        result_idx, result_val = result[i]
        assert result_idx == idx
        assert result_val == val


# def test_average_by():
#     """Test average_by function with different projections."""
#     # Test with integer array and double projection
#     arr = Array[int32]([int32(1), int32(2), int32(3), int32(4), int32(5)])

#     # Create a simple averager for int32
#     class Int32Averager:
#         def GetZero(self) -> int32:
#             return int32(0)

#         def Add(self, a: int32, b: int32) -> int32:
#             return a + b

#         def DivideByInt(self, a: int32, n: int32) -> int32:
#             return int32(a / n)

#     averager = Int32Averager()

#     # Test double projection: (1*2 + 2*2 + 3*2 + 4*2 + 5*2) / 5 = 30 / 5 = 6.0
#     def double(x: int32) -> int32:
#         return x * 2

#     result = arr.average_by(double, averager)
#     assert abs(result - 6.0) < 1e-10

#     # Test square projection: (1 + 4 + 9 + 16 + 25) / 5 = 55 / 5 = 11.0
#     def square(x: int32) -> int32:
#         return x * x

#     result2 = arr.average_by(square, averager)
#     assert abs(result2 - 11.0) < 1e-10

#     # Test with empty array - should raise error
#     empty_arr = Array[int32]([])
#     with pytest.raises(Exception):  # Should raise "The input array was empty"
#         empty_arr.average_by(double, averager)

#     # Test loose function style
#     from fable_library.array_ import average_by

#     result3 = average_by(double, arr, averager)
#     assert abs(result3 - 6.0) < 1e-10


def test_pydantic_array_as_field_type():
    """Test that FSharpArray can be used directly as a Pydantic field type."""

    class ModelWithArray(BaseModel):
        items: array.FSharpArray

    arr = array.FSharpArray([1, 2, 3])
    model = ModelWithArray(items=arr)
    assert type(model.items).__name__ == "FSharpArray"
    assert list(model.items) == [1, 2, 3]


def test_pydantic_array_json_serialization():
    """Test JSON serialization of Pydantic models with FSharpArray."""

    class ModelWithArray(BaseModel):
        items: array.FSharpArray

    arr = array.FSharpArray([1, 2, 3])
    model = ModelWithArray(items=arr)
    assert model.model_dump_json() == '{"items":[1,2,3]}'
    assert model.model_dump() == {"items": [1, 2, 3]}


def test_pydantic_array_from_list():
    """Test that Pydantic can create FSharpArray from Python list input."""

    class ModelWithArray(BaseModel):
        items: array.FSharpArray

    model = ModelWithArray(items=[4, 5, 6])
    assert type(model.items).__name__ == "FSharpArray"
    assert list(model.items) == [4, 5, 6]


def test_pydantic_array_json_schema():
    """Test JSON Schema generation for Pydantic models with FSharpArray."""

    class ModelWithArray(BaseModel):
        items: array.FSharpArray

    schema = ModelWithArray.model_json_schema()
    assert schema["properties"]["items"]["type"] == "array"


def test_pydantic_typed_array():
    """Test FSharpArray with typed elements in Pydantic model."""

    class ModelWithTypedArray(BaseModel):
        numbers: array.FSharpArray

    arr = array.FSharpArray([int32(10), int32(20), int32(30)], "Int32")
    model = ModelWithTypedArray(numbers=arr)
    assert model.model_dump_json() == '{"numbers":[10,20,30]}'


def test_pydantic_nested_model_with_array():
    """Test nested Pydantic model with FSharpArray and other Fable types."""

    class ComplexModel(BaseModel):
        name: str
        scores: array.FSharpArray
        # int32 values are plain Python ints
        age: int

    # Use FSharpArray with Float64 type for proper serialization
    model = ComplexModel(
        name="Test",
        scores=array.FSharpArray([95.5, 87.3, 92.1], "Float64"),
        age=int32(25),
    )
    json_str = model.model_dump_json()
    assert '"name":"Test"' in json_str
    assert '"age":25' in json_str
    assert "95.5" in json_str


def test_pydantic_array_json_deserialization():
    """Test JSON deserialization into Pydantic models with FSharpArray."""

    class Container(BaseModel):
        items: array.FSharpArray

    json_str = '{"items": [1, 2, 3, 4, 5]}'
    c = Container.model_validate_json(json_str)
    assert list(c.items) == [1, 2, 3, 4, 5]
    assert type(c.items).__name__ == "FSharpArray"


def test_pydantic_array_round_trip():
    """Test round-trip serialization/deserialization preserves FSharpArray."""

    class Data(BaseModel):
        values: array.FSharpArray

    # Use typed array for proper serialization of numeric values
    original = Data(values=array.FSharpArray([10, 20, 30], "Int32"))
    json_str = original.model_dump_json()
    restored = Data.model_validate_json(json_str)
    assert list(restored.values) == [10, 20, 30]
    assert type(restored.values).__name__ == "FSharpArray"


# ---------------------------------------------------------------------------
# Native numeric aggregate fast paths (sum / average / min / max / contains)
#
# These assert the native typed-storage fast path is equivalent to the
# Python-callback path, which is exercised by building a Generic array from the
# SAME wrapper objects: the callback path's wrapper arithmetic wraps identically,
# so it is a faithful oracle for the native path.
# ---------------------------------------------------------------------------

# Numeric element strategies keyed by array type (reuse the module-level ones).
_NUMERIC_ARRAY_TYPES = ["Int8", "UInt8", "Int16", "UInt16", "Int32", "UInt32", "Int64", "UInt64", "Float32", "Float64"]
_INT_ARRAY_TYPES = ["Int8", "UInt8", "Int16", "UInt16", "Int32", "UInt32", "Int64", "UInt64"]

_ZERO = {
    "Int8": sbyte(0),
    "UInt8": byte(0),
    "Int16": int16(0),
    "UInt16": uint16(0),
    "Int32": int32(0),
    "UInt32": uint32(0),
    "Int64": int64(0),
    "UInt64": uint64(0),
    "Float32": float32(0.0),
    "Float64": float64(0.0),
}


class _Adder:
    """Minimal IGenericAdder.

    For most widths `GetZero` returns a typed wrapper, so callback-path arithmetic
    wraps at the element width on its own. Int32 is represented as a plain Python
    `int`, which is arbitrary precision, so for that width the callback normalizes
    explicitly -- exactly what the compiler emits for int32 arithmetic.
    """

    def __init__(self, array_type: str) -> None:
        self._zero = _ZERO[array_type]
        self._is_int32 = array_type == "Int32"

    def GetZero(self) -> Any:
        return self._zero

    def Add(self, a: Any, b: Any) -> Any:
        return int32(a + b) if self._is_int32 else a + b


class _Averager(_Adder):
    def DivideByInt(self, a: Any, n: int) -> Any:
        # `/` on two F# ints truncates toward zero; the wrapper types already do
        # this, a plain `int` does not.
        return int32(int(a / n)) if self._is_int32 else a / n


class _Comparer:
    def Compare(self, a: Any, b: Any) -> int:
        return (a > b) - (a < b)


def _typed_and_generic(array_type: str, elements: list[Any]) -> tuple[Any, Any]:
    typed = Array(array_type=array_type, elements=list(elements))
    generic = Array(array_type="Generic", elements=list(elements))
    return typed, generic


def _agg_eq(a: Any, b: Any) -> bool:
    """Equality that treats two NaNs as equal (float inf + -inf sums produce NaN)."""
    import math

    fa, fb = float(a), float(b)
    if math.isnan(fa) and math.isnan(fb):
        return True
    return bool(a == b)


@pytest.mark.parametrize("array_type", _NUMERIC_ARRAY_TYPES)
@given(data=st.data())
def test_native_sum_matches_callback(array_type: str, data: st.DataObject) -> None:
    """Native sum on typed storage equals the callback path (value and type)."""
    elements = data.draw(st.lists(array_types[array_type], min_size=0, max_size=64))
    typed, generic = _typed_and_generic(array_type, elements)
    adder = _Adder(array_type)
    typed_sum = typed.sum(adder)
    generic_sum = generic.sum(adder)
    assert _agg_eq(typed_sum, generic_sum)
    # Result type is preserved: the wrapper for most widths, and the plain builtin
    # for Int32/Float64, which no longer have one.
    expected_type = {"Int32": "int", "Float64": "float"}.get(array_type, array_type)
    assert type(typed_sum).__name__ == expected_type


@pytest.mark.parametrize("array_type", _NUMERIC_ARRAY_TYPES)
@given(data=st.data())
def test_native_average_matches_callback(array_type: str, data: st.DataObject) -> None:
    """Native average on typed storage equals the callback path."""
    elements = data.draw(st.lists(array_types[array_type], min_size=1, max_size=64))
    typed, generic = _typed_and_generic(array_type, elements)
    averager = _Averager(array_type)
    assert _agg_eq(typed.average(averager), generic.average(averager))


@pytest.mark.parametrize("array_type", _NUMERIC_ARRAY_TYPES)
def test_native_average_empty_raises(array_type: str) -> None:
    """Average of an empty typed array raises, like the callback path."""
    empty = Array(array_type=array_type, elements=[])
    with pytest.raises(Exception):
        empty.average(_Averager(array_type))


@pytest.mark.parametrize("array_type", _INT_ARRAY_TYPES)
@given(data=st.data())
def test_native_min_max_matches_callback(array_type: str, data: st.DataObject) -> None:
    """Native min/max on integer storage equals the callback path (by value)."""
    elements = data.draw(st.lists(array_types[array_type], min_size=1, max_size=64))
    typed, generic = _typed_and_generic(array_type, elements)
    comparer = _Comparer()
    assert typed.max(comparer) == generic.max(comparer)
    assert typed.min(comparer) == generic.min(comparer)


@pytest.mark.parametrize("array_type", _INT_ARRAY_TYPES)
def test_native_min_max_empty_raises(array_type: str) -> None:
    """Min/max of an empty typed array raises, like the callback path."""
    empty = Array(array_type=array_type, elements=[])
    with pytest.raises(Exception):
        empty.max(_Comparer())
    with pytest.raises(Exception):
        empty.min(_Comparer())


@pytest.mark.parametrize("array_type", _NUMERIC_ARRAY_TYPES)
@given(data=st.data())
def test_native_contains_matches_callback(array_type: str, data: st.DataObject) -> None:
    """Native contains on typed storage equals the callback path."""
    elements = data.draw(st.lists(array_types[array_type], min_size=0, max_size=64))
    typed, generic = _typed_and_generic(array_type, elements)
    # Draw a probe value of the same element type (present or absent).
    value = data.draw(array_types[array_type])
    assert typed.contains(value, None) == generic.contains(value, None)


# Cross-type probes: the probe value is not representable as the element type, so
# the native fast path bails out (`try_native_contains` returns None) and the
# scan falls back to `rich_compare`, preserving Python's cross-type equality
# (2 == 2.0, True == 1). The typed (native) path must agree with the generic
# (callback) oracle in every case.
@pytest.mark.parametrize(
    ("array_type", "elements", "probe", "expected"),
    [
        # int storage probed with a float that equals / doesn't equal an element
        ("Int32", [1, 2, 3], 2.0, True),
        ("Int32", [1, 2, 3], 2.5, False),
        # int storage probed with a bool (True == 1 in Python)
        ("Int32", [0, 1], True, True),
        # float storage probed with an int
        ("Float64", [1.0, 2.0], 2, True),
        ("Float64", [1.0, 2.0], 3, False),
        # bool storage probed with an int (extract::<bool> rejects a plain int)
        ("Bool", [True, False], 1, True),
        ("Bool", [True, False], 0, True),
        ("Bool", [True], 2, False),
    ],
)
def test_native_contains_cross_type_fallback(array_type: str, elements: list[Any], probe: Any, expected: bool) -> None:
    """Cross-type probes fall back to rich_compare; native == callback == Python."""
    typed = Array(array_type=array_type, elements=list(elements))
    generic = Array(array_type="Generic", elements=list(elements))
    assert typed.contains(probe, None) == expected
    assert typed.contains(probe, None) == generic.contains(probe, None)


# ---------------------------------------------------------------------------
# Value semantics for generic (PyObject) storage.
#
# Generic storage is a plain Vec: cloning deep-copies element references, so a
# copy/sort never aliases the source's storage. These guard against the previous
# Arc<Mutex> sharing where sort()/copy() mutated the source in place.
# ---------------------------------------------------------------------------


def test_generic_copy_is_independent() -> None:
    arr = Array(array_type="Generic", elements=[3, 1, 2])
    copied = arr.copy()
    copied[0] = 99
    assert list(arr) == [3, 1, 2], "mutating the copy must not affect the source"
    assert list(copied) == [99, 1, 2]


def test_generic_sort_does_not_mutate_source() -> None:
    arr = Array(array_type="Generic", elements=[3, 1, 2])
    result = arr.sort(_Comparer())
    assert list(arr) == [3, 1, 2], "sort() must not mutate the source array"
    assert list(result) == [1, 2, 3]


@given(elements=st.lists(st.integers(), min_size=0, max_size=64))
def test_generic_copy_round_trip(elements: list[int]) -> None:
    arr = Array(array_type="Generic", elements=list(elements))
    copied = arr.copy()
    assert list(copied) == list(elements)
    # Independent: appending/replacing in the copy leaves the source untouched.
    if elements:
        copied[0] = "changed"
        assert list(arr) == list(elements)


def test_bytes_from_generic_array() -> None:
    arr = Array(array_type="Generic", elements=[byte(1), byte(2), byte(255)])
    assert bytes(arr) == b"\x01\x02\xff"


def test_bytes_from_empty_generic_array() -> None:
    assert bytes(Array(array_type="Generic", elements=[])) == b""


@pytest.mark.parametrize(
    "elements, error",
    [
        (["a"], TypeError),
        ([None], TypeError),
        ([1.5], TypeError),
        ([300], ValueError),
        ([-1], ValueError),
    ],
)
def test_bytes_from_generic_array_rejects_non_bytes(elements: list[Any], error: type[Exception]) -> None:
    arr = Array(array_type="Generic", elements=elements)
    with pytest.raises(error):
        bytes(arr)


def test_bytes_from_bool_array() -> None:
    arr = Array(array_type="Bool", elements=[True, False, True])
    assert bytes(arr) == b"\x01\x00\x01"


def test_bytes_from_bool_array_matches_generic_array() -> None:
    elements = [True, False, True]
    assert bytes(Array(array_type="Bool", elements=elements)) == bytes(Array(array_type="Generic", elements=elements))


_SORT_BY_ARRAY_TYPES = [*_NUMERIC_ARRAY_TYPES, "Bool", "Generic"]


def _sort_by_elements(array_type: str, values: list[int]) -> list[Any]:
    if array_type == "Bool":
        return [value % 2 == 0 for value in values]
    return values


@pytest.mark.parametrize("array_type", _SORT_BY_ARRAY_TYPES)
@given(values=st.lists(st.integers(min_value=0, max_value=100), min_size=0, max_size=200))
def test_sort_by_projects_each_element_once(array_type: str, values: list[int]) -> None:
    elements = _sort_by_elements(array_type, values)
    arr = Array(array_type=array_type, elements=list(elements))
    projected: list[Any] = []

    def projection(x: Any) -> int:
        projected.append(x)
        return -int(x)

    result = arr.sort_by(projection, _Comparer())
    assert list(result) == sorted(elements, key=lambda x: -int(x))
    assert list(arr) == elements
    assert projected == (elements if len(elements) > 1 else [])


@pytest.mark.parametrize("array_type", _SORT_BY_ARRAY_TYPES)
@given(values=st.lists(st.integers(min_value=0, max_value=100), min_size=0, max_size=200))
def test_sort_in_place_by_projects_each_element_once(array_type: str, values: list[int]) -> None:
    elements = _sort_by_elements(array_type, values)
    arr = Array(array_type=array_type, elements=list(elements))
    projected: list[Any] = []

    def projection(x: Any) -> int:
        projected.append(x)
        return -int(x)

    array.sort_in_place_by(projection, arr, _Comparer())
    assert list(arr) == sorted(elements, key=lambda x: -int(x))
    assert projected == (elements if len(elements) > 1 else [])


@given(values=st.lists(st.integers(min_value=0, max_value=5), min_size=0, max_size=200))
def test_sort_by_is_stable(values: list[int]) -> None:
    elements = list(enumerate(values))
    expected = sorted(elements, key=lambda pair: pair[1])
    assert list(array.sort_by(lambda pair: pair[1], elements, _Comparer())) == expected
    arr = Array(array_type="Generic", elements=list(elements))
    arr.sort_in_place_by(lambda pair: pair[1], _Comparer())
    assert list(arr) == expected


def test_sort_by_without_comparer() -> None:
    assert list(array.sort_by(lambda x: -x, [3, 1, 2])) == [3, 2, 1]
    assert list(Array(array_type="Int32", elements=[3, 1, 2]).sort_by(lambda x: -x)) == [3, 2, 1]


def test_sort_by_descending_without_comparer() -> None:
    assert list(array.sort_by_descending(lambda x: -x, [3, 1, 2])) == [1, 2, 3]
    arr = Array(array_type="Int32", elements=[3, 1, 2])
    assert list(array.sort_by_descending(lambda x: x, arr)) == [3, 2, 1]


_ELEMENT_TYPES: list[tuple[str, type]] = [
    ("Int8", sbyte),
    ("UInt8", byte),
    ("Int16", int16),
    ("UInt16", uint16),
    ("Int32", int),
    ("UInt32", uint32),
    ("Int64", int64),
    ("UInt64", uint64),
    ("Float32", float32),
    ("Float64", float),
    ("Bool", bool),
]


@pytest.mark.parametrize(("array_type", "element_type"), _ELEMENT_TYPES)
def test_sort_by_gives_the_projection_the_element_type(array_type: str, element_type: type) -> None:
    def elements() -> Array[Any]:
        return Array(array_type=array_type, elements=[element_type(1), element_type(0), element_type(1)])

    seen: list[type] = []

    def projection(x: Any) -> Any:
        seen.append(type(x))
        return x

    elements().sort_by(projection, _Comparer())
    array.sort_by(projection, elements(), _Comparer())
    elements().sort_in_place_by(projection, _Comparer())
    array.sort_by_descending(projection, elements(), _Comparer())
    elements().sort_in_place_with(lambda x, y: seen.append(type(x)) or 0)
    assert len(seen) > 12
    assert set(seen) == {element_type}


@pytest.mark.parametrize("array_type", ["Int32", "Generic"])
def test_sort_in_place_by_sorts_the_array_as_it_is_after_all_projections(array_type: str) -> None:
    arr = Array(array_type=array_type, elements=[30, 10, 20])

    def projection(x: int) -> int:
        if x == 20:
            arr[0] = 99
        return x

    arr.sort_in_place_by(projection, _Comparer())
    assert list(arr) == [10, 20, 99]


@pytest.mark.parametrize("array_type", ["Int32", "Generic"])
def test_sort_by_projection_can_write_to_the_source(array_type: str) -> None:
    arr = Array(array_type=array_type, elements=[30, 10, 20])

    def projection(x: int) -> int:
        if x == 20:
            arr[0] = 99
        return x

    assert list(arr.sort_by(projection, _Comparer())) == [10, 20, 30]
    assert list(arr) == [99, 10, 20]


@pytest.mark.parametrize("array_type", ["Int32", "Generic"])
def test_sort_in_place_by_leaves_the_array_untouched_on_error(array_type: str) -> None:
    arr = Array(array_type=array_type, elements=[3, 1, 4, 2])

    def projection(x: int) -> int:
        if x == 4:
            raise ValueError("boom")
        return x

    with pytest.raises(ValueError, match="boom"):
        arr.sort_in_place_by(projection, _Comparer())
    assert list(arr) == [3, 1, 4, 2]


@pytest.mark.parametrize("array_type", ["Int32", "UInt8", "Generic"])
@pytest.mark.parametrize("change", ["delete", "insert"])
@pytest.mark.parametrize("at", [3, 2])
def test_sort_in_place_by_raises_when_the_projection_changes_the_length(array_type: str, change: str, at: int) -> None:
    arr = Array(array_type=array_type, elements=[3, 1, 4, 2])

    def projection(x: Any) -> Any:
        if x == at:
            if change == "delete":
                del arr[0]
            else:
                arr.insert(0, x)
        return x

    with pytest.raises(RuntimeError, match="array length changed"):
        arr.sort_in_place_by(projection, _Comparer())


class _FailingComparer:
    def __init__(self, stop: int) -> None:
        self.stop = stop
        self.calls = 0

    def Compare(self, a: Any, b: Any) -> int:
        self.calls += 1
        if self.calls > self.stop:
            raise ValueError("boom")
        return (a > b) - (a < b)


@pytest.mark.parametrize("array_type", ["Int32", "Generic"])
@given(
    elements=st.lists(st.integers(min_value=0, max_value=1000), min_size=2, max_size=300),
    stop=st.integers(min_value=0, max_value=300),
)
def test_sort_by_raises_the_error_of_the_comparer(array_type: str, elements: list[int], stop: int) -> None:
    arr = Array(array_type=array_type, elements=list(elements))
    comparer = _FailingComparer(stop)
    try:
        result = list(arr.sort_by(lambda x: x, comparer))
    except ValueError:
        assert comparer.calls == stop + 1
    else:
        assert result == sorted(elements)

    in_place = Array(array_type=array_type, elements=list(elements))
    comparer = _FailingComparer(stop)
    try:
        in_place.sort_in_place_by(lambda x: x, comparer)
    except ValueError:
        assert comparer.calls == stop + 1
        assert list(in_place) == elements
    else:
        assert list(in_place) == sorted(elements)


class _NeverEqualComparer:
    def Compare(self, a: Any, b: Any) -> int:
        return -1 if a < b else 1


@given(values=st.lists(st.integers(min_value=0, max_value=5), min_size=0, max_size=300))
def test_sort_by_with_a_comparer_that_never_returns_zero(values: list[int]) -> None:
    result = list(array.sort_by(lambda x: x, values, _NeverEqualComparer()))
    assert sorted(result) == sorted(values)


@pytest.mark.parametrize("array_type", [*_INT_ARRAY_TYPES, "Generic"])
def test_sort_raises_the_error_of_the_comparer(array_type: str) -> None:
    rng = random.Random(1)

    def check(sort: Any, elements: list[int], expected: list[int], stop: int) -> None:
        arr = Array(array_type=array_type, elements=list(elements))
        comparer = _FailingComparer(stop)
        try:
            result = sort(arr, comparer)
        except ValueError:
            assert comparer.calls == stop + 1
        else:
            assert [int(x) for x in result] == expected

    for _ in range(200):
        size = rng.randrange(2, 300)
        elements = [rng.randrange(100) for _ in range(size)]
        stop = rng.randrange(size * 4)
        ascending = sorted(elements)
        descending = ascending[::-1]
        check(lambda arr, comparer: arr.sort(comparer), elements, ascending, stop)
        check(lambda arr, comparer: arr.sort_with(comparer.Compare), elements, ascending, stop)
        check(lambda arr, comparer: arr.sort_in_place(comparer) or arr, elements, ascending, stop)
        check(lambda arr, comparer: arr.sort_in_place_with(comparer.Compare) or arr, elements, ascending, stop)
        check(lambda arr, comparer: array.sort_descending(arr, comparer), elements, descending, stop)
        check(lambda arr, comparer: array.sort_by_descending(lambda x: x, arr, comparer), elements, descending, stop)


@given(values=st.lists(st.integers(min_value=0, max_value=5), min_size=0, max_size=200))
def test_sort_with_is_stable(values: list[int]) -> None:
    elements = list(enumerate(values))
    arr = Array(array_type="Generic", elements=list(elements))
    result = arr.sort_with(lambda a, b: (a[1] > b[1]) - (a[1] < b[1]))
    assert list(result) == sorted(elements, key=lambda pair: pair[1])
