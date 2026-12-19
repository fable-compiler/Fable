// ignore_for_file: file_names, non_constant_identifier_names
import 'dart:math' as dart_math;

import 'Types.dart' as types;

BigInt fromInt32(int value) => BigInt.from(value);

BigInt fromInt64(int value) => BigInt.from(value);

BigInt fromZero() => BigInt.zero;

BigInt fromOne() => BigInt.one;

BigInt fromString(String value) => BigInt.parse(value);

BigInt op_Implicit(num value) => BigInt.from(value);

BigInt parse(String value) => BigInt.parse(value);

bool tryParse(String value, types.FSharpRef<BigInt> result) {
  final parsed = BigInt.tryParse(value);
  result.contents = parsed ?? BigInt.zero;
  return parsed != null;
}

BigInt get get_Zero => BigInt.zero;

BigInt get get_One => BigInt.one;

BigInt get get_MinusOne => BigInt.from(-1);

bool get_IsZero(BigInt value) => value == BigInt.zero;

bool get_IsOne(BigInt value) => value == BigInt.one;

bool get_IsEven(BigInt value) => (value & BigInt.one) == BigInt.zero;

bool get_IsPowerOfTwo(BigInt value) =>
    value > BigInt.zero && (value & (value - BigInt.one)) == BigInt.zero;

int get_Sign(BigInt value) => value.sign;

BigInt op_Addition(BigInt x, BigInt y) => x + y;

BigInt op_Subtraction(BigInt x, BigInt y) => x - y;

BigInt op_Multiply(BigInt x, BigInt y) => x * y;

// Dart's `/` returns a double and `%` is never negative, so use the truncating
// `~/` and `remainder` to match .NET BigInteger.
BigInt op_Division(BigInt x, BigInt y) => x ~/ y;

BigInt op_Modulus(BigInt x, BigInt y) => x.remainder(y);

BigInt op_UnaryNegation(BigInt x) => -x;

BigInt op_UnaryPlus(BigInt x) => x;

BigInt op_LogicalNot(BigInt x) => ~x;

BigInt op_LeftShift(BigInt x, int shift) => x << shift;

BigInt op_RightShift(BigInt x, int shift) => x >> shift;

BigInt op_BitwiseAnd(BigInt x, BigInt y) => x & y;

BigInt op_BitwiseOr(BigInt x, BigInt y) => x | y;

BigInt op_ExclusiveOr(BigInt x, BigInt y) => x ^ y;

bool op_Equality(BigInt x, BigInt y) => x == y;

bool op_Inequality(BigInt x, BigInt y) => x != y;

bool op_LessThan(BigInt x, BigInt y) => x < y;

bool op_LessThanOrEqual(BigInt x, BigInt y) => x <= y;

bool op_GreaterThan(BigInt x, BigInt y) => x > y;

bool op_GreaterThanOrEqual(BigInt x, BigInt y) => x >= y;

BigInt add(BigInt x, BigInt y) => x + y;

BigInt subtract(BigInt x, BigInt y) => x - y;

BigInt multiply(BigInt x, BigInt y) => x * y;

BigInt divide(BigInt x, BigInt y) => x ~/ y;

BigInt remainder(BigInt x, BigInt y) => x.remainder(y);

BigInt negate(BigInt x) => -x;

BigInt abs(BigInt x) => x.abs();

int sign(BigInt x) => x.sign;

BigInt min(BigInt x, BigInt y) => x <= y ? x : y;

BigInt max(BigInt x, BigInt y) => x >= y ? x : y;

BigInt minMagnitude(BigInt x, BigInt y) => x.abs() <= y.abs() ? x : y;

BigInt maxMagnitude(BigInt x, BigInt y) => x.abs() >= y.abs() ? x : y;

BigInt clamp(BigInt x, BigInt min, BigInt max) {
  if (x < min) return min;
  if (x > max) return max;
  return x;
}

double log2(BigInt x) {
  if (x.isNegative) return double.nan;
  if (x == BigInt.zero) return double.negativeInfinity;

  final value = x.toDouble();
  if (value.isFinite) {
    return dart_math.log(value) / dart_math.ln2;
  }

  var remaining = x;
  var bitLength = 0;
  const chunk = 0x100000000;
  final chunkValue = BigInt.from(chunk);
  while (remaining >= chunkValue) {
    remaining >>= 32;
    bitLength += 32;
  }
  while (remaining != BigInt.zero) {
    remaining >>= 1;
    bitLength++;
  }
  return (bitLength - 1).toDouble();
}

double log10(BigInt x) => log2(x) * dart_math.ln2 / dart_math.ln10;

double ln(BigInt x) => log2(x) * dart_math.ln2;

double log(BigInt x, [double? base]) {
  if (base == null) return ln(x);
  if (base == 1) return double.nan;
  if (base <= 0 || base.isInfinite) return double.nan;
  return ln(x) / dart_math.log(base);
}

BigInt ilog2(BigInt x) {
  if (x.isNegative) throw ArgumentError.value(x, 'x', 'Value must be non-negative');
  if (x == BigInt.zero) throw ArgumentError.value(x, 'x', 'Value must be positive');

  var remaining = x;
  var result = 0;
  const chunk = 0x100000000;
  final chunkValue = BigInt.from(chunk);
  while (remaining >= chunkValue) {
    remaining >>= 32;
    result += 32;
  }
  while (remaining > BigInt.one) {
    remaining >>= 1;
    result++;
  }
  return BigInt.from(result);
}

int compare(BigInt x, BigInt y) => x.compareTo(y);

int compareTo(BigInt x, BigInt y) => x.compareTo(y);

bool equals(BigInt x, BigInt y) => x == y;

int getHashCode(BigInt x) => x.hashCode;

String toString(BigInt x) => x.toString();

dynamic divRem(
  BigInt x,
  BigInt y, [
  types.FSharpRef<BigInt>? remainderRef,
]) {
  final quotient = x ~/ y;
  final modulus = x.remainder(y);
  if (remainderRef != null) {
    remainderRef.contents = modulus;
    return quotient;
  }
  return types.Tuple2(quotient, modulus);
}

int toSByte(BigInt x) => x.toSigned(8).toInt();

int toInt16(BigInt x) => x.toSigned(16).toInt();

int toInt32(BigInt x) => x.toSigned(32).toInt();

int toInt64(BigInt x) => x.toSigned(64).toInt();

int toByte(BigInt x) => x.toUnsigned(8).toInt();

int toUInt16(BigInt x) => x.toUnsigned(16).toInt();

int toUInt32(BigInt x) => x.toUnsigned(32).toInt();

int toUInt64(BigInt x) => x.toUnsigned(64).toInt();

double toSingle(BigInt x) => x.toDouble();

double toDouble(BigInt x) => x.toDouble();

List<int> toByteArray(BigInt value) {
  if (value == BigInt.zero) {
    return [0];
  }

  final isNegative = value.isNegative;
  var remaining = value;
  final sentinel = isNegative ? BigInt.from(-1) : BigInt.zero;
  final bytes = <int>[];

  do {
    bytes.add((remaining & BigInt.from(0xff)).toInt());
    remaining = remaining >> 8;
  } while (remaining != sentinel);

  final highByte = bytes.last;
  if (isNegative != ((highByte & 0x80) != 0)) {
    bytes.add(isNegative ? 0xff : 0);
  }

  return bytes;
}

BigInt fromByteArray(List<int>? bytes) {
  if (bytes == null) {
    throw ArgumentError.notNull('bytes');
  }
  if (bytes.isEmpty) {
    return BigInt.zero;
  }

  var value = BigInt.zero;
  for (var index = bytes.length - 1; index >= 0; index--) {
    value = (value << 8) | BigInt.from(bytes[index]);
  }

  if ((bytes.last & 0x80) != 0) {
    value -= BigInt.one << (bytes.length * 8);
  }

  return value;
}
