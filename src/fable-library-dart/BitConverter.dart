import 'dart:typed_data';

import 'System.dart' as system;

bool isLittleEndian() => true;

List<int> getBytesBoolean(bool value) => [value ? 1 : 0];
List<int> getBytesChar(int value) => getBytesUInt16(value);

List<int> getBytesInt16(int value) {
  final data = ByteData(2)..setInt16(0, value, Endian.little);
  return List<int>.generate(2, data.getUint8);
}

List<int> getBytesUInt16(int value) {
  final data = ByteData(2)..setUint16(0, value, Endian.little);
  return List<int>.generate(2, data.getUint8);
}

List<int> getBytesInt32(int value) {
  final data = ByteData(4)..setInt32(0, value, Endian.little);
  return List<int>.generate(4, data.getUint8);
}

List<int> getBytesUInt32(int value) {
  final data = ByteData(4)..setUint32(0, value, Endian.little);
  return List<int>.generate(4, data.getUint8);
}

List<int> getBytesInt64(int value) {
  final data = ByteData(8)..setInt64(0, value, Endian.little);
  return List<int>.generate(8, data.getUint8);
}

List<int> getBytesUInt64(int value) {
  final data = ByteData(8)..setUint64(0, value, Endian.little);
  return List<int>.generate(8, data.getUint8);
}

List<int> getBytesSingle(double value) {
  final data = ByteData(4)..setFloat32(0, value, Endian.little);
  return List<int>.generate(4, data.getUint8);
}

List<int> getBytesDouble(double value) {
  final data = ByteData(8)..setFloat64(0, value, Endian.little);
  return List<int>.generate(8, data.getUint8);
}

double int64BitsToDouble(int value) {
  final data = ByteData(8)..setInt64(0, value, Endian.little);
  return data.getFloat64(0, Endian.little);
}

int doubleToInt64Bits(double value) {
  final data = ByteData(8)..setFloat64(0, value, Endian.little);
  return data.getInt64(0, Endian.little);
}

bool toBoolean(List<int> bytes, [int startIndex = 0]) => bytes[startIndex] != 0;
int toChar(List<int> bytes, [int startIndex = 0]) =>
    toUInt16(bytes, startIndex);
int toInt16(List<int> bytes, [int startIndex = 0]) => ByteData.sublistView(
  Uint8List.fromList(bytes),
  startIndex,
  startIndex + 2,
).getInt16(0, Endian.little);
int toUInt16(List<int> bytes, [int startIndex = 0]) => ByteData.sublistView(
  Uint8List.fromList(bytes),
  startIndex,
  startIndex + 2,
).getUint16(0, Endian.little);
int toInt32(List<int> bytes, [int startIndex = 0]) => ByteData.sublistView(
  Uint8List.fromList(bytes),
  startIndex,
  startIndex + 4,
).getInt32(0, Endian.little);
int toUInt32(List<int> bytes, [int startIndex = 0]) => ByteData.sublistView(
  Uint8List.fromList(bytes),
  startIndex,
  startIndex + 4,
).getUint32(0, Endian.little);
int toInt64(List<int> bytes, [int startIndex = 0]) => ByteData.sublistView(
  Uint8List.fromList(bytes),
  startIndex,
  startIndex + 8,
).getInt64(0, Endian.little);
int toUInt64(List<int> bytes, [int startIndex = 0]) => ByteData.sublistView(
  Uint8List.fromList(bytes),
  startIndex,
  startIndex + 8,
).getUint64(0, Endian.little);
double toSingle(List<int> bytes, [int startIndex = 0]) => ByteData.sublistView(
  Uint8List.fromList(bytes),
  startIndex,
  startIndex + 4,
).getFloat32(0, Endian.little);
double toDouble(List<int> bytes, [int startIndex = 0]) => ByteData.sublistView(
  Uint8List.fromList(bytes),
  startIndex,
  startIndex + 8,
).getFloat64(0, Endian.little);

String toString(List<int> bytes, [int? startIndex, int? length]) {
  final offset = startIndex ?? 0;
  final count = length ?? (bytes.length - offset);
  return bytes
      .sublist(offset, offset + count)
      .map(
        (b) => b.toUnsigned(8).toRadixString(16).padLeft(2, '0').toUpperCase(),
      )
      .join('-');
}
