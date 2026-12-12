import os
import re
from collections.abc import Awaitable

from .array_ import Array
from .core import uint8


_LINE_BREAK = re.compile(r"\r\n|\r|\n")


def _split_lines(text: str) -> Array[str]:
    lines = _LINE_BREAK.split(text)
    if lines[-1] == "":
        lines.pop()
    return Array[str](lines)


def _join_lines(lines: Array[str]) -> str:
    return "".join(f"{line or ''}\n" for line in lines)


def read_all_text(file_name: str) -> str:
    with open(file_name, "rb") as f:
        return f.read().decode("utf-8-sig", "replace")


def read_all_text_async(file_name: str) -> Awaitable[str]:
    async def read_all_text_async() -> str:
        return read_all_text(file_name)

    return read_all_text_async()


def read_all_lines(file_name: str) -> Array[str]:
    return _split_lines(read_all_text(file_name))


def read_all_lines_async(file_name: str) -> Awaitable[Array[str]]:
    async def _read_all_lines_async() -> Array[str]:
        return _split_lines(read_all_text(file_name))

    return _read_all_lines_async()


def read_all_bytes(file_name: str) -> Array[uint8]:
    with open(file_name, "rb") as f:
        return Array[uint8](uint8(x) for x in f.read())


def read_all_bytes_async(file_name: str) -> Awaitable[Array[uint8]]:
    async def read_all_bytes_async() -> Array[uint8]:
        return read_all_bytes(file_name)

    return read_all_bytes_async()


def write_all_text(file_name: str, text: str) -> None:
    with open(file_name, "w", encoding="utf-8", newline="") as f:
        f.write(text)


def write_all_text_async(file_name: str, text: str) -> Awaitable[None]:
    async def write_all_text_async() -> None:
        write_all_text(file_name, text)

    return write_all_text_async()


def write_all_lines(file_name: str, lines: Array[str]) -> None:
    write_all_text(file_name, _join_lines(lines))


def write_all_lines_async(file_name: str, lines: Array[str]) -> Awaitable[None]:
    async def write_all_lines_async() -> None:
        write_all_text(file_name, _join_lines(lines))

    return write_all_lines_async()


def write_all_bytes(file_name: str, data: Array[uint8]) -> None:
    with open(file_name, "wb") as f:
        f.write(bytes(data))


def write_all_bytes_async(file_name: str, data: Array[uint8]) -> Awaitable[None]:
    async def write_all_bytes_async() -> None:
        write_all_bytes(file_name, data)

    return write_all_bytes_async()


def delete(path: str) -> None:
    os.remove(path)


def move(source: str, destination: str) -> None:
    os.rename(source, destination)


def copy(source: str, destination: str) -> None:
    with open(source, "rb") as f:
        data = f.read()
    with open(destination, "wb") as f:
        f.write(data)


def exists(path: str) -> bool:
    return os.path.exists(path)


def replace(source_file_name: str, destination_file_name: str, destination_backup_file_name: str) -> None:
    with open(destination_file_name, "rb") as f:
        data = f.read()
    with open(destination_backup_file_name, "wb") as f:
        f.write(data)
    os.replace(source_file_name, destination_file_name)


__all__ = [
    "copy",
    "delete",
    "exists",
    "move",
    "read_all_bytes",
    "read_all_bytes_async",
    "read_all_lines",
    "read_all_lines_async",
    "read_all_text",
    "read_all_text_async",
    "replace",
    "write_all_bytes",
    "write_all_bytes_async",
    "write_all_lines",
    "write_all_lines_async",
    "write_all_text",
    "write_all_text_async",
]
