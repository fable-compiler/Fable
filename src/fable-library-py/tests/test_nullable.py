"""Tests for `nullable`, which generated code uses to initialize pattern matching variables."""

import pytest
from fable_library.util import nullable


def test_one_parameter_returns_a_tuple_of_length_one() -> None:
    assert nullable[int]() == (None,)


def test_several_parameters_return_one_none_each() -> None:
    assert nullable[int, str]() == (None, None)
    assert nullable[int, str, int]() == (None, None, None)


def test_generic_parameter_counts_as_one() -> None:
    assert nullable[tuple[int, str]]() == (None,)
    assert nullable[int, tuple[int, str]]() == (None, None)


def test_calls_with_different_parameter_counts_are_independent() -> None:
    one = nullable[int]
    two = nullable[int, str]
    assert one() == (None,)
    assert two() == (None, None)


def test_unhashable_parameter_is_accepted() -> None:
    assert nullable[[], int]() == (None, None)


def test_without_parameters_raises_type_error() -> None:
    with pytest.raises(TypeError, match="Must specify type parameters"):
        nullable()
