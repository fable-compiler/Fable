import copy
import pickle

from fable_library.async_builder import OperationCanceledError, OperationCanceledException


def test_operation_canceled_error_keeps_its_message_rules() -> None:
    assert str(OperationCanceledError()) == "The operation was canceled"
    assert str(OperationCanceledError("")) == "The operation was canceled"
    assert str(OperationCanceledError("m")) == "m"
    assert OperationCanceledError().inner_exception is None


def test_operation_canceled_exception_survives_copy_and_pickle() -> None:
    error = OperationCanceledException("", ValueError("inner"))
    for restored in (copy.copy(error), pickle.loads(pickle.dumps(error))):
        assert type(restored) is OperationCanceledException
        assert str(restored) == ""
        assert str(restored.inner_exception) == "inner"
