// ignore_for_file: file_names, non_constant_identifier_names
import 'dart:math' as dart_math;

import 'Decimal.dart' as decimal;
import 'System.dart' as system;
import 'Types.dart' as types;

BigInt fromInt32(int value) => BigInt.from(value);

BigInt fromInt64(int value) => BigInt.from(value);

BigInt fromUInt64(int value) => BigInt.from(value).toUnsigned(64);

BigInt fromZero() => BigInt.zero;

BigInt fromOne() => BigInt.one;

BigInt fromString(String value) => BigInt.parse(value);

BigInt fromDouble(double value) => BigInt.from(value.truncate());

BigInt fromDecimal(decimal.Decimal value) =>
    BigInt.parse(value.truncate().toString());

BigInt pow(BigInt value, int exponent) => value.pow(exponent);

decimal.Decimal fromBigInt(BigInt value) =>
    decimal.Decimal.parse(value.toString());

decimal.Decimal toDecimal(BigInt value) =>
    decimal.Decimal.parse(value.toString());

BigInt op_Implicit(num value) => BigInt.from(value);

// Keep decimal scales aligned with the JS target and reject them before
// constructing an enormous BigInt.
const int maxDecimalScale = 323228496;

bool _isDotNetWhite(String ch) {
  if (ch.isEmpty) return false;
  final code = ch.codeUnitAt(0);
  return ch == ' ' || (code >= 9 && code <= 13);
}

String _trimLeadingWhite(String text, int style) {
  if ((style & 1) == 0) return text;
  var start = 0;
  while (start < text.length && _isDotNetWhite(text[start])) {
    start++;
  }
  return text.substring(start);
}

String _trimTrailingWhite(String text, int style) {
  if ((style & 2) == 0) return text;
  var end = text.length;
  while (end > 0 && _isDotNetWhite(text[end - 1])) {
    end--;
  }
  return text.substring(0, end);
}

String _stripTrailingNuls(String text) {
  var end = text.length;
  while (end > 0 && text.codeUnitAt(end - 1) == 0) {
    end--;
  }
  return text.substring(0, end);
}

String _normalizeTrailingNuls(String text, int style) {
  if (!text.contains('\u0000')) {
    return _trimTrailingWhite(text, style);
  }
  final nulIndex = text.indexOf('\u0000');
  final suffix = text.substring(nulIndex).replaceAll('\u0000', '');
  if (suffix.isNotEmpty) return text;
  text = text.substring(0, nulIndex);
  return _trimTrailingWhite(text, style);
}

String _normalizeBinaryTrailingNuls(String text, int style) {
  if (!text.contains('\u0000')) {
    return _trimTrailingWhite(text, style);
  }
  final nulIndex = text.indexOf('\u0000');
  final prefix = text.substring(0, nulIndex);
  final suffix = text.substring(nulIndex).replaceAll('\u0000', '');
  if (suffix.isNotEmpty) {
    if ((style & 2) == 0) return text;
    for (var i = 0; i < suffix.length; i++) {
      final code = suffix.codeUnitAt(i);
      if (code != 32 && (code < 9 || code > 13)) return text;
    }
  }
  return prefix;
}

String _normalizeRadixTrailingNuls(String text, int style) {
  if (!text.contains('\u0000')) {
    return _trimTrailingWhite(text, style);
  }
  final nulIndex = text.indexOf('\u0000');
  final suffix = text.substring(nulIndex).replaceAll('\u0000', '');
  if (suffix.isNotEmpty) return text;
  return text.substring(0, nulIndex);
}

Never _argumentForStyle() {
  throw system.ArgumentException_$ctor_Z384F8060(
    'Invalid NumberStyles.',
    'style',
  );
}

void _checkStyle(int style) {
  if (style < 0 ||
      style > 2047 ||
      ((style & 512) != 0 && (style & ~515) != 0) ||
      ((style & 512) != 0 && (style & 1024) != 0)) {
    _argumentForStyle();
  }
}

BigInt parse(dynamic value, [dynamic arg2, dynamic arg3]) {
  final style = arg2 is int ? arg2 : 7;
  if (value == null)
    throw system.ArgumentNullException_$ctor_Z721C83C5('value');
  if (value.trim().isEmpty)
    throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');

  var text = value;
  _checkStyle(style);
  if (style == 516 || style == 544 || style == 1539) {
    throw system.ArgumentException_$ctor_Z384F8060(
      'Invalid NumberStyles.',
      'style',
    );
  }
  if ((style == 1027 || style == 1026) && (style & 512) != 0) {
    throw system.ArgumentException_$ctor_Z384F8060(
      'Invalid NumberStyles.',
      'style',
    );
  }

  final hexStyle = (style & 512) != 0;
  final binaryStyle = (style & 1024) != 0;

  if (hexStyle) {
    text = _trimLeadingWhite(text, style);
    text = _normalizeRadixTrailingNuls(text, style);
    if (!RegExp(r'^[0-9A-Fa-f]+$').hasMatch(text)) {
      throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
    }
    var parsed = BigInt.tryParse(text, radix: 16);
    if (parsed == null)
      throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
    final signNibble = int.parse(text.substring(0, 1), radix: 16);
    if (signNibble >= 8) parsed -= BigInt.from(16).pow(text.length);
    return parsed;
  }

  if (binaryStyle) {
    text = _trimLeadingWhite(text, style);
    text = _normalizeBinaryTrailingNuls(text, style);
    if (!RegExp(r'^[01]+$').hasMatch(text)) {
      throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
    }
    var parsed = BigInt.tryParse(text, radix: 2);
    if (parsed == null)
      throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
    if (text.startsWith('1')) parsed -= BigInt.from(2).pow(text.length);
    return parsed;
  }

  text = _trimLeadingWhite(text, style);
  text = _normalizeTrailingNuls(text, style);
  if (text.startsWith('- ') || text.startsWith('+ ')) {
    throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
  }
  if ((text.startsWith('- ') || text.startsWith('+ ')) && text.contains('¤')) {
    throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
  }
  var normalized = text;
  if ((style & 256) != 0) {
    final currencyCount = '¤'.allMatches(normalized).length;
    if (currencyCount > 1) {
      throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
    }
    if (currencyCount == 1) {
      normalized = normalized.replaceFirst('¤', '');
    }
  }
  normalized = _trimLeadingWhite(normalized, style);
  normalized = _trimTrailingWhite(normalized, style);
  if (normalized.contains('_') || text.contains(' '))
    throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
  var negative = false;
  if ((style & 8) != 0 &&
      !normalized.startsWith('-') &&
      !normalized.startsWith('+')) {
    if (normalized.endsWith('-')) {
      negative = true;
      normalized = normalized.substring(0, normalized.length - 1);
      normalized = _trimTrailingWhite(normalized, style);
    } else if (normalized.endsWith('+')) {
      normalized = normalized.substring(0, normalized.length - 1);
      normalized = _trimTrailingWhite(normalized, style);
    }
  }
  if ((style & 16) != 0 &&
      normalized.startsWith('(') &&
      normalized.endsWith(')')) {
    negative = true;
    normalized = normalized.substring(1, normalized.length - 1);
    normalized = _trimLeadingWhite(normalized, style);
    normalized = _trimTrailingWhite(normalized, style);
    if (normalized.startsWith('-') || normalized.startsWith('+')) {
      throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
    }
  }
  if ((style & 4) != 0) {
    if (normalized.startsWith('-')) {
      negative = true;
      normalized = normalized.substring(1);
      if (text.contains('¤')) {
        normalized = normalized.trim();
      } else if (normalized.isNotEmpty && _isDotNetWhite(normalized[0])) {
        throw system.FormatException_$ctor_Z721C83C5(
          'Invalid BigInteger value.',
        );
      }
    } else if (normalized.startsWith('+')) {
      normalized = normalized.substring(1);
      if (text.contains('¤')) {
        normalized = normalized.trim();
      } else if (normalized.isNotEmpty && _isDotNetWhite(normalized[0])) {
        throw system.FormatException_$ctor_Z721C83C5(
          'Invalid BigInteger value.',
        );
      }
    }
  }
  if (normalized.contains(',')) {
    if ((style & 64) == 0) {
      throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
    }
    if (!RegExp(r'^\d+(?:,\d*)*(?:\.\d*)?(?:[eE][+-]?\d+)?$')
        .hasMatch(normalized)) {
      throw system.FormatException_$ctor_Z721C83C5('Invalid BigInteger value.');
    }
    normalized = normalized.replaceAll(',', '');
  }
  BigInt? parsed;
  if (RegExp(r'^\d+$').hasMatch(normalized)) {
    parsed = BigInt.tryParse(normalized);
  }
  if (parsed == null && (style & 32) != 0 && normalized.contains('.')) {
    final parts = normalized.split('.');
    if (parts.length == 2) {
      final integral = parts[0].isEmpty ? '0' : parts[0];
      final fraction = parts[1];
      if (RegExp(r'^\d+$').hasMatch(integral) &&
          (fraction.isEmpty || RegExp(r'^\d+$').hasMatch(fraction))) {
        final digits = integral + fraction;
        final coefficient = BigInt.tryParse(digits);
        if (coefficient != null) {
          if (fraction.isEmpty) {
            parsed = BigInt.tryParse(integral);
          } else {
            final divisor = BigInt.from(10).pow(fraction.length);
            if (coefficient.remainder(divisor) == BigInt.zero) {
              parsed = coefficient ~/ divisor;
            }
          }
        }
      }
    }
  }
  if (parsed == null && (style & 128) != 0) {
    final exponentMatch = RegExp(r'^((?:\d+(?:\.\d*)?|\.\d+))[eE]([+-]?\d+)$')
        .firstMatch(normalized);
    if (exponentMatch != null) {
      final coefficientText = exponentMatch.group(1)!;
      final parts = coefficientText.split('.');
      final integral = parts[0];
      final fraction = parts.length == 2 ? parts[1] : '';
      final digits = integral + fraction;
      final significant = digits.replaceFirst(RegExp(r'0+$'), '');

      if (significant.isEmpty) {
        parsed = BigInt.zero;
      } else {
        var exponentText = exponentMatch.group(2)!;
        var exponentSign = 1;
        if (exponentText.startsWith('-')) {
          exponentSign = -1;
          exponentText = exponentText.substring(1);
        } else if (exponentText.startsWith('+')) {
          exponentText = exponentText.substring(1);
        }

        final exponentMagnitude = int.tryParse(exponentText);
        if (exponentMagnitude == null) {
          if (exponentSign > 0) {
            throw system.OverflowException_$ctor_Z721C83C5(
              'The value could not be parsed.',
            );
          }
          throw system.FormatException_$ctor_Z721C83C5(
            'Invalid BigInteger value.',
          );
        }

        final exponent = exponentSign * exponentMagnitude;
        final scale = exponent + integral.length - significant.length;
        if (scale < 0) {
          throw system.FormatException_$ctor_Z721C83C5(
            'Invalid BigInteger value.',
          );
        }
        if (scale > maxDecimalScale) {
          throw system.OverflowException_$ctor_Z721C83C5(
            'The value could not be parsed.',
          );
        }

        final coefficient = BigInt.tryParse(significant);
        if (coefficient == null) {
          throw system.FormatException_$ctor_Z721C83C5(
            'Invalid BigInteger value.',
          );
        }
        parsed = coefficient * BigInt.from(10).pow(scale);
      }
    }
  }
  if (parsed == null)
    throw system.FormatException_$ctor_Z721C83C5(
      'The value could not be parsed.',
    );
  if (negative) parsed = -parsed;
  return parsed;
}

bool tryParse(dynamic value, [dynamic arg2, dynamic arg3, dynamic arg4]) {
  types.FSharpRef<BigInt>? result;
  final style = arg2 is int ? arg2 : 7;
  _checkStyle(style);
  if (arg2 is types.FSharpRef<BigInt>) {
    result = arg2;
  } else if (arg3 is types.FSharpRef<BigInt>) {
    result = arg3;
  } else if (arg4 is types.FSharpRef<BigInt>) {
    result = arg4;
  }
  result?.contents = BigInt.zero;
  if (value == null) return false;
  try {
    final parsed = parse(value, style);
    result?.contents = parsed;
    return true;
  } on system.ArgumentException {
    rethrow;
  } on system.FormatException {
    return false;
  } on system.ArgumentNullException {
    return false;
  } catch (_) {
    return false;
  }
  /* final parsed = BigInt.tryParse(value.trim());
  if (parsed == null) return false;
  result?.contents = parsed;
  return true;
  */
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
  if (x.isNegative)
    throw ArgumentError.value(x, 'x', 'Value must be non-negative');
  if (x == BigInt.zero)
    throw ArgumentError.value(x, 'x', 'Value must be positive');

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

dynamic divRem(BigInt x, BigInt y, [types.FSharpRef<BigInt>? remainderRef]) {
  final quotient = x ~/ y;
  final modulus = x.remainder(y);
  if (remainderRef != null) {
    remainderRef.contents = modulus;
    return quotient;
  }
  return types.Tuple2(quotient, modulus);
}

Never _throwBigIntRange(String name) {
  throw system.OverflowException_$ctor_Z721C83C5(
    'BigInteger value exceeds $name range',
  );
}

int toChar(BigInt x) {
  if (x < BigInt.zero || x > BigInt.from(0xffff)) _throwBigIntRange('Char');
  return x.toUnsigned(16).toInt();
}

int toSByte(BigInt x) {
  if (x < BigInt.from(-128) || x > BigInt.from(127)) _throwBigIntRange('SByte');
  return x.toSigned(8).toInt();
}

int toInt16(BigInt x) {
  if (x < BigInt.from(-32768) || x > BigInt.from(32767))
    _throwBigIntRange('Int16');
  return x.toSigned(16).toInt();
}

int toInt32(BigInt x) {
  if (x < BigInt.from(-2147483648) || x > BigInt.from(2147483647))
    _throwBigIntRange('Int32');
  return x.toSigned(32).toInt();
}

int toInt64(BigInt x) {
  if (x < -(BigInt.one << 63) || x > (BigInt.one << 63) - BigInt.one)
    _throwBigIntRange('Int64');
  return x.toSigned(64).toInt();
}

int toByte(BigInt x) {
  if (x < BigInt.zero || x > BigInt.from(255)) _throwBigIntRange('Byte');
  return x.toUnsigned(8).toInt();
}

int toUInt16(BigInt x) {
  if (x < BigInt.zero || x > BigInt.from(65535)) _throwBigIntRange('UInt16');
  return x.toUnsigned(16).toInt();
}

int toUInt32(BigInt x) {
  if (x < BigInt.zero || x > BigInt.from(4294967295))
    _throwBigIntRange('UInt32');
  return x.toUnsigned(32).toInt();
}

int toUInt64(BigInt x) {
  if (x < BigInt.zero || x > (BigInt.one << 64) - BigInt.one)
    _throwBigIntRange('UInt64');
  return x.toSigned(64).toInt();
}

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
