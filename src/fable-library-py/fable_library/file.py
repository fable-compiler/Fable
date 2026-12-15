import os
from collections.abc import Awaitable

from .array_ import Array
from .core import uint8


def read_all_text(file_name: str) -> str:
    with open(file_name) as f:
        return f.read()


def read_all_text_async(file_name: str) -> Awaitable[str]:
    async def read_all_text_async():
        with open(file_name) as f:
            return f.read()

    return read_all_text_async()


def read_all_lines(file_name: str) -> Array[str]:
    with open(file_name) as f:
        return Array[str]([line.strip("\n") for line in f.readlines()])


def read_all_lines_async(file_name: str) -> Awaitable[Array[str]]:
    async def _read_all_lines_async():
        with open(file_name) as f:
            return Array[str]([line.strip("\n") for line in f.readlines()])

    return _read_all_lines_async()


def read_all_bytes(file_name: str) -> Array[uint8]:
    with open(file_name, "rb") as f:
        return Array[uint8](uint8(x) for x in f.read())


def read_all_bytes_async(file_name: str) -> Awaitable[Array[uint8]]:
    async def read_all_bytes_async() -> Array[uint8]:
        return read_all_bytes(file_name)

    return read_all_bytes_async()


def write_all_text(file_name: str, text: str) -> None:
    with open(file_name, "w") as f:
        f.write(text)


def write_all_text_async(file_name: str, text: str) -> Awaitable[None]:
    async def write_all_text_async():
        with open(file_name, "w") as f:
            f.write(text)

    return write_all_text_async()


def write_all_lines(file_name: str, lines: Array[str]) -> None:
    with open(file_name, "w") as f:
        f.write("\n".join(lines))


def write_all_lines_async(file_name: str, lines: Array[str]) -> Awaitable[None]:
    async def write_all_lines_async():
        with open(file_name, "w") as f:
            f.write("\n".join(lines))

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
