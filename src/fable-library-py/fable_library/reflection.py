from __future__ import annotations

import functools
from collections.abc import Callable
from dataclasses import dataclass
from typing import Any, cast

from .array_ import Array
from .core import FSharpRef, float32, int32, option
from .record import Record
from .types import IntegerTypes
from .union import Union as FsUnion
from .util import combine_hash_codes, equal_arrays_with


Constructor = type[Any]

EnumCase = tuple[str, IntegerTypes]
# A field's reflection tuple is (fsharp_name, type). Targets that mangle field names for the
# runtime representation (Python snake_cases record slots) emit an optional 3rd element carrying
# the actual attribute/slot name, so `PropertyInfo.Name` (element 0) can stay the pristine F# name
# while value access resolves the real attribute. Older compiled output emits the 2-tuple form.
FieldInfo = tuple[str, "TypeInfo"] | tuple[str, "TypeInfo", str]
PropertyInfo = FieldInfo
ParameterInfo = FieldInfo


def _field_attr_name(field: FieldInfo) -> str:
    """Runtime attribute/slot name for a reflection field.

    Element 0 is the F# field name reported by `PropertyInfo.Name`; when a 3rd element is present
    it is the (possibly mangled) attribute name used for the actual `getattr`/`setattr`.
    """
    return field[2] if len(field) > 2 else field[0]


@dataclass
class CaseInfo:
    declaringType: TypeInfo
    tag: int
    name: str
    fields: list[FieldInfo]
    case_constructor: type[Any] | None = None


@dataclass
class MethodInfo:
    name: str
    parameters: Array[ParameterInfo]
    returnType: TypeInfo


@dataclass
class TypeInfo:
    fullname: str
    generics: Array[TypeInfo] | None = None
    construct: Constructor | None = None
    parent: TypeInfo | None = None
    fields: Callable[[], list[FieldInfo]] | None = None
    cases: Callable[[], list[CaseInfo]] | None = None
    enum_cases: list[EnumCase] | None = None

    def __str__(self) -> str:
        return full_name(self)

    def __eq__(self, other: Any) -> bool:
        return equals(self, other)

    def __hash__(self) -> int:
        hashes: list[int] = [int32(hash(x)) for x in self.generics or []]
        hashes.append(int32(hash(self.fullname)))
        return int(combine_hash_codes(hashes))


def class_type(
    fullname: str,
    generics: Array[TypeInfo] | None = None,
    construct: Constructor | None = None,
    parent: TypeInfo | None = None,
) -> TypeInfo:
    return TypeInfo(fullname, generics, construct, parent)


def union_type(
    fullname: str,
    generics: Array[TypeInfo],
    construct: type[FsUnion],
    cases: Callable[[], list[list[FieldInfo]]],
    case_constructors: list[type[Any]] | None = None,
) -> TypeInfo:
    def fn() -> list[CaseInfo]:
        caseNames: list[str] = construct.cases()

        def mapper(i: int, fields: list[FieldInfo]) -> CaseInfo:
            case_ctor = case_constructors[i] if case_constructors else None
            return CaseInfo(t, i, caseNames[i], fields, case_ctor)

        return [mapper(i, x) for i, x in enumerate(cases())]

    t: TypeInfo = TypeInfo(fullname, generics, construct, None, None, fn, None)
    return t


def lambda_type(argType: TypeInfo, returnType: TypeInfo):
    return TypeInfo("Microsoft.FSharp.Core.FSharpFunc`2", Array([argType, returnType]))


def delegate_type(*generics: TypeInfo) -> TypeInfo:
    return TypeInfo(f"System.Func`{len(generics)}", Array(generics))


def record_type(
    fullname: str,
    generics: Array[TypeInfo],
    construct: Constructor,
    fields: Callable[[], list[FieldInfo]],
) -> TypeInfo:
    return TypeInfo(fullname, generics, construct, fields=fields)


def anon_record_type(*fields: FieldInfo) -> TypeInfo:
    return TypeInfo("", None, None, None, lambda: list(fields))


def anon_record_type_named(name: str, *fields: FieldInfo) -> TypeInfo:
    return TypeInfo(name, Array([field[1] for field in fields]), None, None, lambda: list(fields))


def _is_anon_record(t: TypeInfo) -> bool:
    return t.fields is not None and t.fullname.startswith("<>f__")


def option_type(generic: TypeInfo) -> TypeInfo:
    t = TypeInfo("Microsoft.FSharp.Core.FSharpOption`1", Array([generic]))
    t.cases = lambda: [
        CaseInfo(t, 0, "None", []),
        CaseInfo(t, 1, "Some", [("value", generic)]),
    ]
    return t


def list_type(generic: TypeInfo) -> TypeInfo:
    return TypeInfo("Microsoft.FSharp.Collections.FSharpList`1", Array([generic]))


def array_type(generic: TypeInfo) -> TypeInfo:
    return TypeInfo(generic.fullname + "[]", Array([generic]))


def multi_array_type(generic: TypeInfo, rank: int) -> TypeInfo:
    return TypeInfo(generic.fullname + "[" + "," * (rank - 1) + "]", Array([generic]))


def enum_type(fullname: str, underlyingType: TypeInfo, enumCases: list[EnumCase]) -> TypeInfo:
    return TypeInfo(fullname, Array([underlyingType]), None, None, None, None, enumCases)


def tuple_type(*generics: TypeInfo) -> TypeInfo:
    return TypeInfo(fullname=f"System.Tuple`{len(generics)}", generics=Array(list(generics)))


obj_type: TypeInfo = TypeInfo(fullname="System.Object")
unit_type: TypeInfo = TypeInfo("Microsoft.FSharp.Core.Unit")
char_type: TypeInfo = TypeInfo("System.Char")
string_type: TypeInfo = TypeInfo("System.String")
bool_type: TypeInfo = TypeInfo("System.Boolean")
int8_type: TypeInfo = TypeInfo("System.SByte")
uint8_type: TypeInfo = TypeInfo("System.Byte")
int16_type: TypeInfo = TypeInfo("System.Int16")
uint16_type: TypeInfo = TypeInfo("System.UInt16")
int32_type: TypeInfo = TypeInfo("System.Int32")
uint32_type: TypeInfo = TypeInfo("System.UInt32")
int64_type: TypeInfo = TypeInfo("System.Int64")
uint64_type: TypeInfo = TypeInfo("System.UInt64")
int128_type: TypeInfo = TypeInfo("System.Int128")
uint128_type: TypeInfo = TypeInfo("System.UInt128")
bigint_type: TypeInfo = TypeInfo("System.Numerics.BigInteger")
nativeint_type: TypeInfo = TypeInfo("System.IntPtr")
unativeint_type: TypeInfo = TypeInfo("System.UIntPtr")
float16_type: TypeInfo = TypeInfo("System.Half")
float32_type: TypeInfo = TypeInfo("System.Single")
float64_type: TypeInfo = TypeInfo("System.Double")
decimal_type: TypeInfo = TypeInfo("System.Decimal")


def equals(t1: TypeInfo, t2: TypeInfo) -> bool:
    if not t1.fullname:
        return not t2.fullname and equal_arrays_with(
            get_record_elements(t1),
            get_record_elements(t2),
            lambda kv1, kv2: kv1[0] == kv2[0] and equals(kv1[1], kv2[1]),
        )

    return t1.fullname == t2.fullname and equal_arrays_with(t1.generics, t2.generics, equals)


def is_generic_type(t: TypeInfo) -> bool:
    return t.generics is not None and len(t.generics) > 0


def get_generic_type_definition(t: TypeInfo):
    if t.generics is None:
        return t

    generics = Array(map(lambda _: obj_type, t.generics))
    return make_generic_type(t, generics) if _is_anon_record(t) else TypeInfo(t.fullname, generics)


def get_generics(t: TypeInfo) -> Array[TypeInfo]:
    return Array[TypeInfo](t.generics) if t.generics else Array[TypeInfo]()


def _with_field_type(field: FieldInfo, field_type: TypeInfo) -> FieldInfo:
    return (field[0], field_type, field[2]) if len(field) == 3 else (field[0], field_type)


def make_generic_type(t: TypeInfo, generics: Array[TypeInfo]) -> TypeInfo:
    if _is_anon_record(t):
        fields = [_with_field_type(field, generic) for field, generic in zip(get_record_elements(t), generics)]
        return anon_record_type_named(t.fullname, *fields)

    return TypeInfo(t.fullname, generics, t.construct, t.parent, t.fields, t.cases)


def create_instance(t: TypeInfo, consArgs: Array[Any]) -> Any:
    # TODO: Check if consArgs length is same as t.construct?
    # (Arg types can still be different)
    if callable(t.construct):
        return t.construct(*(consArgs or []))
    else:
        raise ValueError(f"Cannot access constructor of {t.fullname}")


def get_value(propertyInfo: PropertyInfo, v: Any) -> Any:
    return getattr(v, _field_attr_name(propertyInfo))


def name(info: FieldInfo | (TypeInfo | CaseInfo)) -> str:
    if isinstance(info, tuple):
        return info[0]

    elif isinstance(info, TypeInfo):
        elem_type = get_element_type(info)
        if elem_type is not None:
            return name(elem_type) + info.fullname[info.fullname.rfind("[") :]

        if _is_anon_record(info):
            return info.fullname

        i = info.fullname.rfind(".")
        return info.fullname if i == -1 else info.fullname[i + 1 :]
    else:
        return info.name


def full_name(t: TypeInfo) -> str:
    elem_type = get_element_type(t)
    if elem_type is not None:
        return full_name(elem_type) + t.fullname[t.fullname.rfind("[") :]

    if not t.generics:
        return t.fullname

    gen = ",".join([full_name(x) for x in t.generics])
    return f"{t.fullname}[{gen}]"


def namespace(t: TypeInfo) -> str:
    elem_type = get_element_type(t)
    if elem_type is not None:
        return namespace(elem_type)

    if _is_anon_record(t):
        return ""

    i = t.fullname.rfind(".")
    return "" if i == -1 else t.fullname[0:i]


def is_array(t: TypeInfo) -> bool:
    return t.fullname.endswith(("[]", ",]"))


def is_enum(t: TypeInfo) -> bool:
    return t.enum_cases is not None and len(t.enum_cases) > 0


def is_subclass_of(t1: TypeInfo, t2: TypeInfo) -> bool:
    return t1.parent is not None and ((t1.parent == t2) or is_subclass_of(t1.parent, t2))


def is_erased_to_number(t: TypeInfo) -> bool:
    return is_enum(t) or t.fullname in [
        int8_type.fullname,
        uint8_type.fullname,
        int16_type.fullname,
        uint16_type.fullname,
        int32_type.fullname,
        uint32_type.fullname,
        float32_type.fullname,
        float64_type.fullname,
    ]


def is_instance_of_type(t: TypeInfo, o: Any) -> bool:
    if t.fullname == obj_type.fullname:
        return True

    if isinstance(o, bool):
        return t.fullname == bool_type.fullname

    if isinstance(o, str):
        return t.fullname == string_type.fullname

    if isinstance(o, float32):
        return t.fullname in (float32_type.fullname, float16_type.fullname)

    if isinstance(o, IntegerTypes | float):
        return is_erased_to_number(t)

    if callable(o):
        return is_function(t)

    return t.construct is not None and isinstance(o, t.construct)


def is_record(t: Any) -> bool:
    return (t.fields is not None) if isinstance(t, TypeInfo) else isinstance(t, Record)


def is_tuple(t: TypeInfo) -> bool:
    return t.fullname.startswith("System.Tuple") and not is_array(t)


def is_union(t: Any) -> bool:
    if isinstance(t, TypeInfo):
        return t.cases is not None

    return isinstance(t, FsUnion)


# In .NET this is false for delegates
def is_function(t: TypeInfo) -> bool:
    return t.fullname == "Microsoft.FSharp.Core.FSharpFunc`2"


def get_element_type(t: TypeInfo) -> TypeInfo | None:
    return (t.generics[0] if t.generics else None) if is_array(t) else None


def get_enum_underlying_type(t: TypeInfo):
    return t.generics[0] if t.generics else None


def get_enum_values(t: TypeInfo) -> Array[int]:
    if is_enum(t) and t.enum_cases is not None:
        return Array[int]([int(kv[1]) for kv in t.enum_cases])
    else:
        raise ValueError(f"{t.fullname} is not an enum type")


def get_enum_names(t: TypeInfo) -> Array[str]:
    if is_enum(t) and t.enum_cases is not None:
        return Array[str]([str(kv[0]) for kv in t.enum_cases])
    else:
        raise ValueError(f"{t.fullname} is not an enum type")


def get_enum_case(t: TypeInfo, v: IntegerTypes | str) -> EnumCase:
    if t.enum_cases is None:
        raise ValueError(f"{t.fullname} is not an enum type")

    if isinstance(v, str):
        for kv in t.enum_cases:
            if kv[0] == v:
                return kv

        raise ValueError(f"{v}' was not found in {t.fullname}")

    for kv in t.enum_cases:
        if kv[1] == v:
            return kv

    # .NET returns the number even if it doesn't match any of the cases
    return ("", v)


def get_tuple_elements(t: TypeInfo) -> Array[TypeInfo]:
    if is_tuple(t) and t.generics is not None:
        return Array[TypeInfo](t.generics)
    else:
        raise ValueError(f"{t.fullname} is not a tuple type")


def get_function_elements(t: TypeInfo) -> tuple[TypeInfo, TypeInfo]:
    if is_function(t) and t.generics is not None:
        gen = t.generics
        return (gen[0], gen[1])
    else:
        raise ValueError(f"{t.fullname} is not an F# function type")


def parse_enum(t: TypeInfo, string: str) -> int:
    value: int | None
    try:
        value = int(string)
    except Exception:
        value = None

    return int(get_enum_case(t, value if value else string)[1])


def try_parse_enum(t: TypeInfo, string: str, def_value: FSharpRef[Any]) -> bool:
    try:
        def_value.contents = parse_enum(t, string)
        return True
    except Exception:
        return False


def get_enum_name(t: TypeInfo, v: IntegerTypes) -> str:
    return str(get_enum_case(t, v)[0])


def is_enum_defined(t: TypeInfo, v: str | IntegerTypes) -> bool:
    try:
        kv = get_enum_case(t, v)
        return kv[0] != ""
    except Exception:
        # Suppress error
        pass

    return False


def get_record_elements(t: TypeInfo) -> Array[FieldInfo]:
    if t.fields is not None:
        return Array[FieldInfo](t.fields())
    else:
        raise ValueError(f"{t.fullname} is not an F# record type")


def get_record_fields(v: Any) -> Array[str]:
    if isinstance(v, dict):
        return Array[str](cast(dict[str, Any], v).values())

    return Array[str]([getattr(v, k) for k in v.__slots__])


def get_record_field(v: Any, field: FieldInfo) -> Any:
    if not isinstance(field[0], str):
        raise ValueError("Field not a string.")

    if isinstance(v, dict):
        return v[field[0]]
    return getattr(v, _field_attr_name(field))


def get_tuple_fields(v: tuple[Any, ...]) -> Array[Any]:
    return Array[Any](v)


def get_tuple_field(v: tuple[Any, ...], i: int) -> Any:
    return v[i]


def make_record(t: TypeInfo, values: Array[Any]) -> dict[str, Any]:
    fields = get_record_elements(t)
    if len(fields) != len(values):
        raise ValueError(f"Expected an array of length {len(fields)} but got {len(values)}")

    if t.construct is not None:
        return t.construct(*values)

    def reducer(obj: dict[str, Any], ifield: tuple[int, FieldInfo]):
        i, field = ifield
        obj[field[0]] = values[i]
        return obj

    initial: dict[str, Any] = {}
    return functools.reduce(reducer, enumerate(fields), initial)


def make_tuple[T](values: Array[T], _t: TypeInfo) -> tuple[T, ...]:
    return tuple(values)


def make_union(uci: CaseInfo, values: Array[Any]) -> Any:
    expectedLength = len(uci.fields or [])
    if len(values) != expectedLength:
        raise ValueError(f"Expected an array of length {expectedLength} but got {len(values)}")

    # Options are erased at runtime: None -> None, Some(x) -> x or SomeWrapper
    if uci.declaringType.fullname == "Microsoft.FSharp.Core.FSharpOption`1":
        return None if uci.tag == 0 else option.some(values[0])

    # Use case constructor if available (new tagged_union pattern)
    if uci.case_constructor is not None:
        return uci.case_constructor(*values)

    # Fallback to old pattern via base class construct
    return uci.declaringType.construct(uci.tag, *values) if uci.declaringType.construct else {}


def get_union_cases(t: TypeInfo) -> Array[CaseInfo]:
    if t.cases and callable(t.cases):
        return Array[CaseInfo](t.cases())
    else:
        raise ValueError(f"{t.fullname} is not an F# union type")


# `v` is `Any` because option values are erased at runtime (None / raw value /
# SomeWrapper) and don't share a base class with `Union`.
def get_union_fields(v: Any, t: TypeInfo) -> tuple[CaseInfo, Array[Any]]:
    cases: Array[CaseInfo] = get_union_cases(t)
    # Options are erased at runtime: None -> None, Some(x) -> x or SomeWrapper
    if t.fullname == "Microsoft.FSharp.Core.FSharpOption`1":
        if v is None:
            return (cases[0], Array[Any]([]))
        inner = v.value if isinstance(v, option.SomeWrapper) else v
        return (cases[1], Array[Any]([inner]))
    case: CaseInfo = cases[v.tag]

    return (case, Array[Any](v.fields))


def get_union_case_fields(uci: CaseInfo) -> Array[FieldInfo]:
    return Array[FieldInfo](uci.fields) if uci.fields else Array[FieldInfo]()


def assert_union(x: Any) -> None:
    if not isinstance(x, FsUnion):
        raise Exception("Value is not an F# union type")


def get_case_tag(x: Any) -> int:
    assert_union(x)
    return x.tag


def get_case_name(x: Any) -> str:
    assert_union(x)
    return x.cases()[x.tag]


def get_case_fields(x: Any) -> list[Any]:
    assert_union(x)
    return x.fields


__all__ = [
    "CaseInfo",
    "Constructor",
    "EnumCase",
    "FieldInfo",
    "MethodInfo",
    "ParameterInfo",
    "PropertyInfo",
    "TypeInfo",
    "anon_record_type",
    "anon_record_type_named",
    "array_type",
    "assert_union",
    "bigint_type",
    "bool_type",
    "char_type",
    "class_type",
    "create_instance",
    "decimal_type",
    "delegate_type",
    "enum_type",
    "equals",
    "float16_type",
    "float32_type",
    "float64_type",
    "full_name",
    "get_case_fields",
    "get_case_name",
    "get_case_tag",
    "get_element_type",
    "get_enum_case",
    "get_enum_name",
    "get_enum_names",
    "get_enum_underlying_type",
    "get_enum_values",
    "get_function_elements",
    "get_generic_type_definition",
    "get_generics",
    "get_record_elements",
    "get_record_field",
    "get_record_fields",
    "get_tuple_elements",
    "get_tuple_field",
    "get_tuple_fields",
    "get_union_case_fields",
    "get_union_cases",
    "get_union_fields",
    "get_value",
    "int8_type",
    "int16_type",
    "int32_type",
    "int64_type",
    "int128_type",
    "is_array",
    "is_enum",
    "is_enum_defined",
    "is_erased_to_number",
    "is_function",
    "is_generic_type",
    "is_instance_of_type",
    "is_record",
    "is_subclass_of",
    "is_tuple",
    "is_union",
    "lambda_type",
    "list_type",
    "make_generic_type",
    "make_record",
    "make_tuple",
    "make_union",
    "name",
    "namespace",
    "nativeint_type",
    "obj_type",
    "option_type",
    "parse_enum",
    "record_type",
    "string_type",
    "try_parse_enum",
    "tuple_type",
    "uint8_type",
    "uint16_type",
    "uint32_type",
    "uint64_type",
    "uint128_type",
    "unativeint_type",
    "union_type",
    "unit_type",
]
